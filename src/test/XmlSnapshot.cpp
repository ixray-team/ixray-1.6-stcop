#include "../xrCore/xrCore.h"
#include "../xrCore/FormatParsers/XML/xrXMLParser.h"
#include <cstdio>

namespace XmlSnapshot
{
	bool ReadDocument(const xr_string& Directory, const char* Filename, xr_string& Content)
	{
		CXml Document;
		if (!Document.Load(CONFIG_PATH, Directory.c_str(), Filename) || !Document.GetRoot())
		{
			return false;
		}

		tinyxml2::XMLPrinter Printer(nullptr, true);
		Document.GetRoot()->Accept(&Printer);
		Content = Printer.CStr();
		return true;
	}

	bool Snapshot(const char* File)
	{
		xr_string Relative = File;
		auto Separator = Relative.find_last_of("\\/");
		if (Separator == xr_string::npos)
		{
			return false;
		}
		xr_string Directory = Relative.substr(0, Separator);
		const char* Filename = Relative.c_str() + Separator + 1;
		xr_string First;
		xr_string Cached;
		if (!ReadDocument(Directory, Filename, First) || !ReadDocument(Directory, Filename, Cached) || Cached != First)
		{
			std::fprintf(stderr, "XML read or cache mismatch: %s\n", File);
			return false;
		}
		std::printf("@@@ %s\n%s\n", File, First.c_str());
		return true;
	}
}

int main(int Count, char** Args)
{
	if (Count < 2)
	{
		return 2;
	}
	Debug._initialize(false);
	Core._initialize("TestXmlSnapshot", nullptr, true, "fsgame.ltx");
	bool Success = true;
	for (int Index = 1; Index < Count; ++Index)
	{
		Success &= XmlSnapshot::Snapshot(Args[Index]);
	}
	CXml::InvalidateCache();
	Core._destroy();
	return Success ? 0 : 1;
}
