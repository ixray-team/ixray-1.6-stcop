#pragma once
#include "tinyxml.h"
#include <functional>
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
	bool ApplyOrdered(tinyxml2::XMLElement* Parent, const tinyxml2::XMLElement* Patch) const;
	void GenerateNewDoc(tinyxml2::XMLDocument& Original, tinyxml2::XMLDocument& Modif);
	FS_FileSet GetModifFiles(const char* Path, const char* File);

private:
	void IterateElement(tinyxml2::XMLElement* Start, std::function<void(tinyxml2::XMLElement*, EOverrideMode)> Callback);
	void ApplyNewNode(tinyxml2::XMLNode* Parent, tinyxml2::XMLElement* Inner);
	EOverrideMode GetOverrideMode(tinyxml2::XMLElement* Element) const;
};