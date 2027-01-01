// Loads a Win64 DLL image into memory: sections, relocations, imports, protections, DllMain.
#pragma once

#include <cstdint>
#include <string>
#include <unordered_map>

class PeImage
{
public:
	PeImage() = default;
	PeImage(const PeImage&) = delete;
	PeImage& operator=(const PeImage&) = delete;
	~PeImage();

	// false and a reason in Error when the file is missing, malformed or needs a missing feature
	bool Load(const std::string& Path, std::string& Error);

	// Address of an exported function, or nullptr
	void* FindExport(const char* Name) const;

private:
	bool Map(const std::string& File, std::string& Error);
	bool Relocate(std::string& Error);
	bool BindImports(std::string& Error);
	void SetupTls();
	void ReadExports();
	void Protect();
	bool CallDllMain(std::string& Error);

	std::string FileData;
	unsigned char* Base = nullptr;
	size_t ImageSize = 0;
	uint64_t PreferredBase = 0;
	size_t OptionalHeader = 0;
	size_t Sections = 0;
	uint16_t SectionCount = 0;
	std::unordered_map<std::string, void*> Exports;
};
