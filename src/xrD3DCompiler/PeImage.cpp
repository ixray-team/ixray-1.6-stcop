// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "PeImage.h"

#include "ThreadEnvironment.h"
#include "Win32Abi.h"

#include <sys/mman.h>
#include <unistd.h>

#include <algorithm>
#include <cctype>
#include <cstring>
#include <fstream>
#include <iterator>

namespace
{
constexpr uint16_t PeMagic64 = 0x20b;
constexpr uint16_t MachineAmd64 = 0x8664;
constexpr uint32_t DirectoryExport = 0;
constexpr uint32_t DirectoryImport = 1;
constexpr uint32_t DirectoryRelocation = 5;
constexpr uint32_t DirectoryTls = 9;
constexpr uint32_t DirectoryDelayImport = 13;
constexpr uint32_t RelocationAbsolute = 0;
constexpr uint32_t RelocationDir64 = 10;
constexpr uint32_t SectionExecute = 0x20000000;
constexpr uint32_t SectionRead = 0x40000000;
constexpr uint32_t SectionWrite = 0x80000000;
constexpr uint32_t DllProcessAttach = 1;

template <typename T>
T Read(const void* Address)
{
	T Value;
	memcpy(&Value, Address, sizeof(T));
	return Value;
}

struct DataDirectory
{
	uint32_t Rva;
	uint32_t Size;
};

struct SectionHeader
{
	char Name[8];
	uint32_t VirtualSize;
	uint32_t VirtualAddress;
	uint32_t SizeOfRawData;
	uint32_t PointerToRawData;
	uint32_t PointerToRelocations;
	uint32_t PointerToLinenumbers;
	uint16_t NumberOfRelocations;
	uint16_t NumberOfLinenumbers;
	uint32_t Characteristics;
};
static_assert(sizeof(SectionHeader) == 40);

// Offsets inside the PE32+ headers
struct NtLayout
{
	size_t FileHeader;
	size_t OptionalHeader;
	uint16_t SectionCount;
	size_t Sections;
};

bool ParseLayout(const std::string& File, NtLayout& Layout, std::string& Error)
{
	if (File.size() < 0x40 || File[0] != 'M' || File[1] != 'Z')
	{
		Error = "not a PE file";
		return false;
	}

	const uint32_t NtOffset = Read<uint32_t>(File.data() + 0x3c);
	if (NtOffset + 24 + 112 > File.size() || memcmp(File.data() + NtOffset, "PE\0\0", 4) != 0)
	{
		Error = "not a PE file";
		return false;
	}

	Layout.FileHeader = NtOffset + 4;
	Layout.OptionalHeader = Layout.FileHeader + 20;
	if (Read<uint16_t>(File.data() + Layout.FileHeader) != MachineAmd64 || Read<uint16_t>(File.data() + Layout.OptionalHeader) != PeMagic64)
	{
		Error = "not a 64-bit (x86-64) DLL; the 32-bit d3dcompiler_47.dll does not work";
		return false;
	}

	Layout.SectionCount = Read<uint16_t>(File.data() + Layout.FileHeader + 2);
	Layout.Sections = Layout.OptionalHeader + Read<uint16_t>(File.data() + Layout.FileHeader + 16);
	if (Layout.Sections + Layout.SectionCount * sizeof(SectionHeader) > File.size())
	{
		Error = "truncated section table";
		return false;
	}
	return true;
}

DataDirectory GetDirectory(const unsigned char* Headers, size_t OptionalHeader, uint32_t Index)
{
	const uint32_t Count = Read<uint32_t>(Headers + OptionalHeader + 108);
	if (Index >= Count)
	{
		return {0, 0};
	}
	return Read<DataDirectory>(Headers + OptionalHeader + 112 + Index * sizeof(DataDirectory));
}

} // namespace

PeImage::~PeImage()
{
	// The DLL may still hold heap blocks or TLS slots: never unmap a loaded image
}

bool PeImage::Load(const std::string& Path, std::string& Error)
{
	std::ifstream Stream(Path, std::ios::binary);
	if (!Stream)
	{
		Error = "cannot open " + Path;
		return false;
	}
	FileData.assign(std::istreambuf_iterator<char>(Stream), std::istreambuf_iterator<char>());

	if (!Map(FileData, Error) || !Relocate(Error) || !BindImports(Error))
	{
		return false;
	}

	SetupTls();
	ReadExports();
	Protect();
	return CallDllMain(Error);
}

void* PeImage::FindExport(const char* Name) const
{
	const auto It = Exports.find(Name);
	return It != Exports.end() ? It->second : nullptr;
}

bool PeImage::Map(const std::string& File, std::string& Error)
{
	NtLayout Layout;
	if (!ParseLayout(File, Layout, Error))
	{
		return false;
	}
	OptionalHeader = Layout.OptionalHeader;
	Sections = Layout.Sections;
	SectionCount = Layout.SectionCount;

	const char* Optional = File.data() + OptionalHeader;
	PreferredBase = Read<uint64_t>(Optional + 24);
	ImageSize = Read<uint32_t>(Optional + 56);
	const uint32_t HeadersSize = Read<uint32_t>(Optional + 60);

	void* Memory = mmap(nullptr, ImageSize, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (Memory == MAP_FAILED)
	{
		Error = "cannot map the DLL image";
		return false;
	}
	Base = static_cast<unsigned char*>(Memory);
	memcpy(Base, File.data(), std::min<size_t>(HeadersSize, File.size()));

	for (uint16_t Index = 0; Index < SectionCount; ++Index)
	{
		const SectionHeader Section = Read<SectionHeader>(File.data() + Sections + Index * sizeof(SectionHeader));
		const size_t RawSize = std::min(Section.SizeOfRawData, Section.VirtualSize ? Section.VirtualSize : Section.SizeOfRawData);
		if (Section.VirtualAddress + RawSize > ImageSize || Section.PointerToRawData + RawSize > File.size())
		{
			Error = "section outside the image";
			return false;
		}
		memcpy(Base + Section.VirtualAddress, File.data() + Section.PointerToRawData, RawSize);
	}

	if (GetDirectory(Base, OptionalHeader, DirectoryDelayImport).Size != 0)
	{
		Error = "the DLL uses delay-load imports, which are not supported";
		return false;
	}
	return true;
}

bool PeImage::Relocate(std::string& Error)
{
	const DataDirectory Directory = GetDirectory(Base, OptionalHeader, DirectoryRelocation);
	const int64_t Delta = int64_t(uintptr_t(Base) - PreferredBase);

	for (uint32_t Offset = 0; Offset + 8 <= Directory.Size;)
	{
		const unsigned char* Block = Base + Directory.Rva + Offset;
		const uint32_t PageRva = Read<uint32_t>(Block);
		const uint32_t BlockSize = Read<uint32_t>(Block + 4);
		if (BlockSize < 8)
		{
			break;
		}

		for (uint32_t Entry = 8; Entry + 2 <= BlockSize; Entry += 2)
		{
			const uint16_t Value = Read<uint16_t>(Block + Entry);
			const uint32_t Type = Value >> 12;
			const uint32_t Target = PageRva + (Value & 0xfff);
			if (Type == RelocationAbsolute)
			{
				continue;
			}
			if (Type != RelocationDir64 || Target + 8 > ImageSize)
			{
				Error = "unsupported relocation type " + std::to_string(Type);
				return false;
			}
			const uint64_t Address = Read<uint64_t>(Base + Target) + Delta;
			memcpy(Base + Target, &Address, sizeof(Address));
		}
		Offset += BlockSize;
	}
	return true;
}

bool PeImage::BindImports(std::string& Error)
{
	const DataDirectory Directory = GetDirectory(Base, OptionalHeader, DirectoryImport);

	for (uint32_t Offset = 0; Offset + 20 <= Directory.Size; Offset += 20)
	{
		const unsigned char* Descriptor = Base + Directory.Rva + Offset;
		const uint32_t LookupRva = Read<uint32_t>(Descriptor);
		const uint32_t NameRva = Read<uint32_t>(Descriptor + 12);
		const uint32_t AddressRva = Read<uint32_t>(Descriptor + 16);
		if (NameRva == 0)
		{
			break;
		}

		std::string DllName = reinterpret_cast<const char*>(Base + NameRva);
		std::transform(DllName.begin(), DllName.end(), DllName.begin(), [](unsigned char C)
					   { return char(std::tolower(C)); });

		const uint32_t Thunks = LookupRva ? LookupRva : AddressRva;
		for (uint32_t Index = 0;; ++Index)
		{
			const uint64_t Thunk = Read<uint64_t>(Base + Thunks + Index * 8);
			if (Thunk == 0)
			{
				break;
			}

			std::string FunctionName;
			if (Thunk >> 63)
			{
				FunctionName = "#" + std::to_string(Thunk & 0xffff);
			}
			else
			{
				FunctionName = reinterpret_cast<const char*>(Base + uint32_t(Thunk) + 2);
			}

			void* Function = Win32::FindImport(DllName.c_str(), FunctionName.c_str());
			if (Function == nullptr)
			{
				Function = Win32::MakeImportTrap((DllName + "!" + FunctionName).c_str());
			}
			if (Function == nullptr)
			{
				Error = "too many unimplemented imports";
				return false;
			}
			memcpy(Base + AddressRva + Index * 8, &Function, sizeof(Function));
		}
	}
	return true;
}

// Runs after Relocate: the directory holds virtual addresses, not RVAs
void PeImage::SetupTls()
{
	const DataDirectory Directory = GetDirectory(Base, OptionalHeader, DirectoryTls);
	if (Directory.Size == 0)
	{
		return;
	}

	const unsigned char* Table = Base + Directory.Rva;
	const uint64_t TemplateBegin = Read<uint64_t>(Table);
	const uint64_t TemplateEnd = Read<uint64_t>(Table + 8);
	const uint64_t IndexAddress = Read<uint64_t>(Table + 16);
	const uint64_t Callbacks = Read<uint64_t>(Table + 24);
	const uint32_t ZeroSize = Read<uint32_t>(Table + 32);

	const uint32_t Index = 0;
	memcpy(reinterpret_cast<void*>(IndexAddress), &Index, sizeof(Index));
	ThreadEnvironment::SetStaticTls(reinterpret_cast<const void*>(TemplateBegin), size_t(TemplateEnd - TemplateBegin), ZeroSize);
	ThreadEnvironment::SetTlsCallbacks(reinterpret_cast<const uint64_t*>(Callbacks), Base);
}

void PeImage::ReadExports()
{
	const DataDirectory Directory = GetDirectory(Base, OptionalHeader, DirectoryExport);
	if (Directory.Size == 0)
	{
		return;
	}

	const unsigned char* Table = Base + Directory.Rva;
	const uint32_t NameCount = Read<uint32_t>(Table + 24);
	const uint32_t Functions = Read<uint32_t>(Table + 28);
	const uint32_t Names = Read<uint32_t>(Table + 32);
	const uint32_t Ordinals = Read<uint32_t>(Table + 36);

	for (uint32_t Index = 0; Index < NameCount; ++Index)
	{
		const char* Name = reinterpret_cast<const char*>(Base + Read<uint32_t>(Base + Names + Index * 4));
		const uint16_t Ordinal = Read<uint16_t>(Base + Ordinals + Index * 2);
		Exports[Name] = Base + Read<uint32_t>(Base + Functions + Ordinal * 4);
	}
}

void PeImage::Protect()
{
	const size_t PageSize = size_t(sysconf(_SC_PAGESIZE));
	const uint32_t HeadersSize = Read<uint32_t>(Base + OptionalHeader + 60);
	mprotect(Base, (HeadersSize + PageSize - 1) & ~(PageSize - 1), PROT_READ);

	for (uint16_t Index = 0; Index < SectionCount; ++Index)
	{
		const SectionHeader Section = Read<SectionHeader>(Base + Sections + Index * sizeof(SectionHeader));
		const size_t Size = std::max(Section.VirtualSize, Section.SizeOfRawData);
		int Protection = 0;
		if (Section.Characteristics & SectionRead)
		{
			Protection |= PROT_READ;
		}
		if (Section.Characteristics & SectionWrite)
		{
			Protection |= PROT_WRITE;
		}
		if (Section.Characteristics & SectionExecute)
		{
			Protection |= PROT_EXEC;
		}
		mprotect(Base + Section.VirtualAddress, (Size + PageSize - 1) & ~(PageSize - 1), Protection);
	}
}

bool PeImage::CallDllMain(std::string& Error)
{
	const uint32_t EntryRva = Read<uint32_t>(Base + OptionalHeader + 16);
	if (EntryRva == 0)
	{
		return true;
	}

	using DllMainFunction = WIN64API Win32::Bool (*)(void* Instance, Win32::Dword Reason, void* Reserved);
	const auto DllMain = reinterpret_cast<DllMainFunction>(Base + EntryRva);

	ThreadEnvironment::Enter();
	if (!DllMain(Base, DllProcessAttach, nullptr))
	{
		Error = "DllMain failed";
		return false;
	}
	return true;
}
