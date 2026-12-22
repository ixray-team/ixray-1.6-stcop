#pragma once
#include "tinyxml.h"

class CXMLOverride
{
private:
	enum EOverrideMode
	{
		remove,
		add,
		replace,
		none
	};

public:
	void GenerateNewDoc(tinyxml2::XMLDocument& Original, tinyxml2::XMLDocument& Modif);
	FS_FileSet GetModifFiles(const char* File);

private:
	void ApplyElement(tinyxml2::XMLElement* Target, const tinyxml2::XMLElement* Patch) const;
	EOverrideMode GetOverrideMode(const tinyxml2::XMLElement* Element) const;
};
