// ID3D11ShaderReflection for Linux: native ABI objects over the reflection object of d3dcompiler_47.dll.
// The DLL owns the constant buffer, variable and type objects for the lifetime of its reflection object,
// so their wrappers are created on first use and live as long as the reflection wrapper.
#include "ShaderReflection.h"
#include "ThreadEnvironment.h"
#include "Win32Abi.h"

#include <d3d11shader.h>

#include <atomic>
#include <cstring>
#include <memory>
#include <mutex>
#include <unordered_map>

namespace
{
// Calls entry Index of the Win64 vtable of a DLL object
template <typename Result, typename... Args>
Result CallWin64(void* Object, size_t Index, Args... Arguments)
{
	typedef Result(WIN64API * Function)(void*, Args...);
	const Function Method = reinterpret_cast<Function>((*static_cast<void***>(Object))[Index]);
	ThreadEnvironment::Enter();
	return Method(Object, Arguments...);
}

// Vtable entries of the DLL objects, in the order of d3d11shader.h
namespace Slot
{
enum Reflection : size_t
{
	Release = 2,
	GetDesc,
	GetConstantBufferByIndex,
	GetConstantBufferByName,
	GetResourceBindingDesc,
	GetInputParameterDesc,
	GetOutputParameterDesc,
	GetPatchConstantParameterDesc,
	GetVariableByName,
	GetResourceBindingDescByName,
	GetMovInstructionCount,
	GetMovcInstructionCount,
	GetConversionInstructionCount,
	GetBitwiseInstructionCount,
	GetGSInputPrimitive,
	IsSampleFrequencyShader,
	GetNumInterfaceSlots,
	GetMinFeatureLevel,
	GetThreadGroupSize,
	GetRequiresFlags
};

enum ConstantBuffer : size_t
{
	BufferGetDesc,
	BufferGetVariableByIndex,
	BufferGetVariableByName
};

enum Variable : size_t
{
	VariableGetDesc,
	VariableGetType,
	VariableGetBuffer,
	VariableGetInterfaceSlot
};

enum Type : size_t
{
	TypeGetDesc,
	TypeGetMemberTypeByIndex,
	TypeGetMemberTypeByName,
	TypeGetMemberTypeName,
	TypeIsEqual,
	TypeGetSubType,
	TypeGetBaseClass,
	TypeGetNumInterfaces,
	TypeGetInterfaceByIndex,
	TypeIsOfType,
	TypeImplementsInterface
};
} // namespace Slot

class Reflection;

class ReflectionType final : public ID3D11ShaderReflectionType
{
public:
	ReflectionType(Reflection& InOwner, void* InObject)
		: Owner(InOwner), Object(InObject)
	{
	}

	HRESULT STDMETHODCALLTYPE GetDesc(D3D11_SHADER_TYPE_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::TypeGetDesc, Desc);
	}

	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetMemberTypeByIndex(UINT Index) override;
	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetMemberTypeByName(const char* Name) override;

	const char* STDMETHODCALLTYPE GetMemberTypeName(UINT Index) override
	{
		return CallWin64<const char*>(Object, Slot::TypeGetMemberTypeName, Index);
	}

	HRESULT STDMETHODCALLTYPE IsEqual(ID3D11ShaderReflectionType* Type) override
	{
		return CallWin64<HRESULT>(Object, Slot::TypeIsEqual, Unwrap(Type));
	}

	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetSubType() override;
	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetBaseClass() override;

	UINT STDMETHODCALLTYPE GetNumInterfaces() override
	{
		return CallWin64<UINT>(Object, Slot::TypeGetNumInterfaces);
	}

	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetInterfaceByIndex(UINT Index) override;

	HRESULT STDMETHODCALLTYPE IsOfType(ID3D11ShaderReflectionType* Type) override
	{
		return CallWin64<HRESULT>(Object, Slot::TypeIsOfType, Unwrap(Type));
	}

	HRESULT STDMETHODCALLTYPE ImplementsInterface(ID3D11ShaderReflectionType* Base) override
	{
		return CallWin64<HRESULT>(Object, Slot::TypeImplementsInterface, Unwrap(Base));
	}

	// Every type the engine passes back was handed out by this library
	static void* Unwrap(ID3D11ShaderReflectionType* Type)
	{
		return Type != nullptr ? static_cast<ReflectionType*>(Type)->Object : nullptr;
	}

private:
	Reflection& Owner;
	void* Object;
};

class ReflectionVariable final : public ID3D11ShaderReflectionVariable
{
public:
	ReflectionVariable(Reflection& InOwner, void* InObject)
		: Owner(InOwner), Object(InObject)
	{
	}

	HRESULT STDMETHODCALLTYPE GetDesc(D3D11_SHADER_VARIABLE_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::VariableGetDesc, Desc);
	}

	ID3D11ShaderReflectionType* STDMETHODCALLTYPE GetType() override;
	ID3D11ShaderReflectionConstantBuffer* STDMETHODCALLTYPE GetBuffer() override;

	UINT STDMETHODCALLTYPE GetInterfaceSlot(UINT Index) override
	{
		return CallWin64<UINT>(Object, Slot::VariableGetInterfaceSlot, Index);
	}

private:
	Reflection& Owner;
	void* Object;
};

class ReflectionConstantBuffer final : public ID3D11ShaderReflectionConstantBuffer
{
public:
	ReflectionConstantBuffer(Reflection& InOwner, void* InObject)
		: Owner(InOwner), Object(InObject)
	{
	}

	HRESULT STDMETHODCALLTYPE GetDesc(D3D11_SHADER_BUFFER_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::BufferGetDesc, Desc);
	}

	ID3D11ShaderReflectionVariable* STDMETHODCALLTYPE GetVariableByIndex(UINT Index) override;
	ID3D11ShaderReflectionVariable* STDMETHODCALLTYPE GetVariableByName(const char* Name) override;

private:
	Reflection& Owner;
	void* Object;
};

class Reflection final : public ID3D11ShaderReflection
{
public:
	explicit Reflection(void* InObject)
		: Object(InObject)
	{
	}

	HRESULT STDMETHODCALLTYPE QueryInterface(REFIID Id, void** Result) override
	{
		// IUnknown {00000000-0000-0000-C000-000000000046}, ID3D11ShaderReflection {8d536ca1-0cca-4956-a837-786963755584}
		static const unsigned char Unknown[16] = {0, 0, 0, 0, 0, 0, 0, 0, 0xc0, 0, 0, 0, 0, 0, 0, 0x46};
		static const unsigned char ReflectionId[16] = {0xa1, 0x6c, 0x53, 0x8d, 0xca, 0x0c, 0x56, 0x49, 0xa8, 0x37, 0x78, 0x69, 0x63, 0x75, 0x55, 0x84};
		if (Result == nullptr)
		{
			return E_POINTER;
		}
		if (memcmp(&Id, Unknown, 16) == 0 || memcmp(&Id, ReflectionId, 16) == 0)
		{
			AddRef();
			*Result = this;
			return S_OK;
		}
		*Result = nullptr;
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
			CallWin64<ULONG>(Object, Slot::Release);
			delete this;
		}
		return Count;
	}

	HRESULT STDMETHODCALLTYPE GetDesc(D3D11_SHADER_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetDesc, Desc);
	}

	ID3D11ShaderReflectionConstantBuffer* STDMETHODCALLTYPE GetConstantBufferByIndex(UINT Index) override
	{
		return WrapBuffer(CallWin64<void*>(Object, Slot::GetConstantBufferByIndex, Index));
	}

	ID3D11ShaderReflectionConstantBuffer* STDMETHODCALLTYPE GetConstantBufferByName(const char* Name) override
	{
		return WrapBuffer(CallWin64<void*>(Object, Slot::GetConstantBufferByName, Name));
	}

	HRESULT STDMETHODCALLTYPE GetResourceBindingDesc(UINT Index, D3D11_SHADER_INPUT_BIND_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetResourceBindingDesc, Index, Desc);
	}

	HRESULT STDMETHODCALLTYPE GetInputParameterDesc(UINT Index, D3D11_SIGNATURE_PARAMETER_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetInputParameterDesc, Index, Desc);
	}

	HRESULT STDMETHODCALLTYPE GetOutputParameterDesc(UINT Index, D3D11_SIGNATURE_PARAMETER_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetOutputParameterDesc, Index, Desc);
	}

	HRESULT STDMETHODCALLTYPE GetPatchConstantParameterDesc(UINT Index, D3D11_SIGNATURE_PARAMETER_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetPatchConstantParameterDesc, Index, Desc);
	}

	ID3D11ShaderReflectionVariable* STDMETHODCALLTYPE GetVariableByName(const char* Name) override
	{
		return WrapVariable(CallWin64<void*>(Object, Slot::GetVariableByName, Name));
	}

	HRESULT STDMETHODCALLTYPE GetResourceBindingDescByName(const char* Name, D3D11_SHADER_INPUT_BIND_DESC* Desc) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetResourceBindingDescByName, Name, Desc);
	}

	UINT STDMETHODCALLTYPE GetMovInstructionCount() override
	{
		return CallWin64<UINT>(Object, Slot::GetMovInstructionCount);
	}

	UINT STDMETHODCALLTYPE GetMovcInstructionCount() override
	{
		return CallWin64<UINT>(Object, Slot::GetMovcInstructionCount);
	}

	UINT STDMETHODCALLTYPE GetConversionInstructionCount() override
	{
		return CallWin64<UINT>(Object, Slot::GetConversionInstructionCount);
	}

	UINT STDMETHODCALLTYPE GetBitwiseInstructionCount() override
	{
		return CallWin64<UINT>(Object, Slot::GetBitwiseInstructionCount);
	}

	D3D_PRIMITIVE STDMETHODCALLTYPE GetGSInputPrimitive() override
	{
		return CallWin64<D3D_PRIMITIVE>(Object, Slot::GetGSInputPrimitive);
	}

	WINBOOL STDMETHODCALLTYPE IsSampleFrequencyShader() override
	{
		return CallWin64<WINBOOL>(Object, Slot::IsSampleFrequencyShader);
	}

	UINT STDMETHODCALLTYPE GetNumInterfaceSlots() override
	{
		return CallWin64<UINT>(Object, Slot::GetNumInterfaceSlots);
	}

	HRESULT STDMETHODCALLTYPE GetMinFeatureLevel(D3D_FEATURE_LEVEL* Level) override
	{
		return CallWin64<HRESULT>(Object, Slot::GetMinFeatureLevel, Level);
	}

	UINT STDMETHODCALLTYPE GetThreadGroupSize(UINT* SizeX, UINT* SizeY, UINT* SizeZ) override
	{
		return CallWin64<UINT>(Object, Slot::GetThreadGroupSize, SizeX, SizeY, SizeZ);
	}

	UINT64 STDMETHODCALLTYPE GetRequiresFlags() override
	{
		return CallWin64<UINT64>(Object, Slot::GetRequiresFlags);
	}

	ID3D11ShaderReflectionConstantBuffer* WrapBuffer(void* Source)
	{
		return Find(Buffers, Source);
	}

	ID3D11ShaderReflectionVariable* WrapVariable(void* Source)
	{
		return Find(Variables, Source);
	}

	ID3D11ShaderReflectionType* WrapType(void* Source)
	{
		return Find(Types, Source);
	}

private:
	template <typename Wrapper>
	Wrapper* Find(std::unordered_map<void*, std::unique_ptr<Wrapper>>& Wrappers, void* Source)
	{
		if (Source == nullptr)
		{
			return nullptr;
		}
		std::lock_guard<std::mutex> Lock(WrappersLock);
		std::unique_ptr<Wrapper>& Entry = Wrappers[Source];
		if (!Entry)
		{
			Entry = std::make_unique<Wrapper>(*this, Source);
		}
		return Entry.get();
	}

	void* Object;
	std::atomic<ULONG> References = 1;
	std::mutex WrappersLock;
	std::unordered_map<void*, std::unique_ptr<ReflectionConstantBuffer>> Buffers;
	std::unordered_map<void*, std::unique_ptr<ReflectionVariable>> Variables;
	std::unordered_map<void*, std::unique_ptr<ReflectionType>> Types;
};

ID3D11ShaderReflectionType* ReflectionType::GetMemberTypeByIndex(UINT Index)
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::TypeGetMemberTypeByIndex, Index));
}

ID3D11ShaderReflectionType* ReflectionType::GetMemberTypeByName(const char* Name)
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::TypeGetMemberTypeByName, Name));
}

ID3D11ShaderReflectionType* ReflectionType::GetSubType()
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::TypeGetSubType));
}

ID3D11ShaderReflectionType* ReflectionType::GetBaseClass()
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::TypeGetBaseClass));
}

ID3D11ShaderReflectionType* ReflectionType::GetInterfaceByIndex(UINT Index)
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::TypeGetInterfaceByIndex, Index));
}

ID3D11ShaderReflectionType* ReflectionVariable::GetType()
{
	return Owner.WrapType(CallWin64<void*>(Object, Slot::VariableGetType));
}

ID3D11ShaderReflectionConstantBuffer* ReflectionVariable::GetBuffer()
{
	return Owner.WrapBuffer(CallWin64<void*>(Object, Slot::VariableGetBuffer));
}

ID3D11ShaderReflectionVariable* ReflectionConstantBuffer::GetVariableByIndex(UINT Index)
{
	return Owner.WrapVariable(CallWin64<void*>(Object, Slot::BufferGetVariableByIndex, Index));
}

ID3D11ShaderReflectionVariable* ReflectionConstantBuffer::GetVariableByName(const char* Name)
{
	return Owner.WrapVariable(CallWin64<void*>(Object, Slot::BufferGetVariableByName, Name));
}
} // namespace

ID3D11ShaderReflection* ShaderReflection::Wrap(void* Win64Object)
{
	return Win64Object != nullptr ? new Reflection(Win64Object) : nullptr;
}
