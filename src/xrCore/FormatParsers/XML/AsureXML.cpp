#include "stdafx.h"
#include "AsureXML.h"
#include <magic_enum/magic_enum.hpp>

CXMLOverride::EOverrideMode CXMLOverride::GetOverrideMode(const tinyxml2::XMLElement* Element) const
{
	if (Element->Attribute("override"))
	{
		xr_string Copy = Element->Attribute("override");
		std::transform(Copy.begin(), Copy.end(), Copy.begin(), [](unsigned char c) { return std::tolower(c); });

		return magic_enum::enum_cast<EOverrideMode>(Copy).value_or(EOverrideMode::none);
	}

	return EOverrideMode::none;
}

namespace
{
tinyxml2::XMLElement* FindChild(tinyxml2::XMLElement* Parent, const tinyxml2::XMLElement* Patch)
{
	const char* Key = Patch->Attribute("id") ? "id" : "name";
	const char* Value = Patch->Attribute(Key);
	for (auto* Child = Parent->FirstChildElement(Patch->Name()); Child; Child = Child->NextSiblingElement(Patch->Name()))
	{
		if (!Value || Child->Attribute(Key, Value))
		{
			return Child;
		}
	}
	return nullptr;
}
}

void CXMLOverride::ApplyElement(tinyxml2::XMLElement* Target, const tinyxml2::XMLElement* Patch) const
{
	auto* Parent = Target->Parent();
	switch (GetOverrideMode(Patch))
	{
	case EOverrideMode::replace:
		Parent->InsertAfterChild(Target, Patch->DeepClone(Target->GetDocument()));
		Parent->DeleteChild(Target);
		return;
	case EOverrideMode::remove:
		Parent->DeleteChild(Target);
		return;
	case EOverrideMode::add:
		// A document cannot have a second root.
		return;
	case EOverrideMode::none:
		break;
	}

	for (auto* Child = Patch->FirstChildElement(); Child; Child = Child->NextSiblingElement())
	{
		if (GetOverrideMode(Child) == EOverrideMode::add)
		{
			Target->InsertEndChild(Child->DeepClone(Target->GetDocument()));
		}
		else if (auto* Match = FindChild(Target, Child))
		{
			ApplyElement(Match, Child);
		}
	}
}

void CXMLOverride::GenerateNewDoc(tinyxml2::XMLDocument& Original, tinyxml2::XMLDocument& Modif)
{
	auto* Root = Original.RootElement();
	const auto* Patch = Modif.RootElement();
	if (Root && Patch && (GetOverrideMode(Patch) != EOverrideMode::none || xr_strcmp(Root->Name(), Patch->Name()) == 0))
	{
		ApplyElement(Root, Patch);
	}
}

FS_FileSet CXMLOverride::GetModifFiles(const char* File)
{
	xr_string Base = File;
	xr_strlwr(Base.data());
	const size_t Start = Base.find_last_of("/\\") + 1;
	const size_t Dot = Base.find_last_of('.');
	if (Dot == xr_string::npos || Dot < Start)
	{
		return {};
	}

	const xr_string Directory = Base.substr(0, Start);
	const xr_string Extension = Base.substr(Dot);
	const xr_string Prefix = Directory + "mod_" + Base.substr(Start, Dot - Start) + "_";
	FS_FileSet Files;
	FS.file_list(Files, _game_config_, FS_ListFiles, (Prefix + "*" + Extension).c_str());

	// The longest existing base wins, e.g. pda_tasks_16 before pda_tasks or pda.
	std::erase_if(Files, [&](const FS_File& Patch)
	{
		const auto& Name = Patch.name;
		if (Name.find_first_of("/\\", Start) != xr_string::npos)
		{
			return true;
		}
		for (size_t End = Name.find('_', Prefix.size()); End != xr_string::npos; End = Name.find('_', End + 1))
		{
			const size_t Stem = Start + 4; // Skip mod_.
			const xr_string Candidate = Directory + Name.substr(Stem, End - Stem) + Extension;
			if (FS.exist(_game_config_, Candidate.c_str()))
			{
				return true;
			}
		}
		return false;
	});
	return Files;
}
