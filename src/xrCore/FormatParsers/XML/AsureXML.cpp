#include "stdafx.h"
#include "AsureXML.h"
#include <magic_enum/magic_enum.hpp>

CXMLOverride::EOverrideMode CXMLOverride::GetOverrideMode(tinyxml2::XMLElement* Element) const
{
	if (Element->Attribute("override"))
	{
		xr_string Copy = Element->Attribute("override");
		std::transform(Copy.begin(), Copy.end(), Copy.begin(), [](unsigned char c) { return std::tolower(c); });

		return magic_enum::enum_cast<EOverrideMode>(Copy).value_or(EOverrideMode::none);
	}

	return EOverrideMode::none;
}

IC void CXMLOverride::IterateElement(tinyxml2::XMLElement* Start, std::function<void(tinyxml2::XMLElement*, EOverrideMode)> Callback)
{
	if (Start == nullptr)
		return;

	tinyxml2::XMLElement* ModifElement = Start;
	while (ModifElement != nullptr)
	{
		tinyxml2::XMLElement* TestChild = ModifElement->FirstChildElement();
		if (TestChild != nullptr)
		{
			IterateElement(TestChild, Callback);
		}

		EOverrideMode Mode = GetOverrideMode(ModifElement);
		if (Mode != EOverrideMode::none)
		{
			Callback(ModifElement, Mode);
		}

		ModifElement = ModifElement->NextSiblingElement();
	}
}

void CXMLOverride::GenerateNewDoc(tinyxml2::XMLDocument& Original, tinyxml2::XMLDocument& Modif)
{
	auto* OriginalRoot = Original.RootElement();
	auto* ModifElement = Modif.RootElement();
	if (!OriginalRoot || !ModifElement)
	{
		return;
	}

	const auto RootMode = GetOverrideMode(ModifElement);
	if (RootMode != EOverrideMode::none)
	{
		if (RootMode == EOverrideMode::replace)
		{
			Original.InsertAfterChild(OriginalRoot, ModifElement->DeepClone(&Original));
		}
		if (RootMode != EOverrideMode::add)
		{
			Original.DeleteChild(OriginalRoot);
		}
		return;
	}

	xr_vector<tinyxml2::XMLElement*> ParentList;
	IterateElement
	(
		ModifElement,
		[&](tinyxml2::XMLElement* ChildElement, EOverrideMode OverrideMode)
		{
			if (OverrideMode == EOverrideMode::none)
				return;

			ParentList.clear();

			tinyxml2::XMLNode* Parent = ChildElement->Parent();
			while (Parent != nullptr)
			{
				if (Parent->ToElement() != nullptr)
				{
					ParentList.insert(ParentList.begin(), Parent->ToElement());
				}
				Parent = Parent->Parent();
			}

			if (OverrideMode == EOverrideMode::remove || OverrideMode == EOverrideMode::replace)
			{
				ParentList.push_back(ChildElement);

				tinyxml2::XMLElement* IterateElement = Original.FirstChildElement(ParentList[0]->Value());
				ParentList.erase(ParentList.begin());
				
				tinyxml2::XMLNode* MyParent = nullptr;
				for (auto Element : ParentList)
				{
					if (IterateElement == nullptr)
					{
						break;
					}

					const char* IDAttrib = Element->Attribute("id");
					
					IterateElement = IterateElement->FirstChildElement(Element->Value());
					if (IDAttrib)
					{
						shared_str IDAttribShared = IDAttrib;
						while (IterateElement != nullptr)
						{
							auto CheckID = IterateElement->Attribute("id");
							if (!I_ASSERT_M(CheckID, "XML element %s doesn't contains ID while others does!", Element->Value()))
							{
								IterateElement = nullptr;
							}
							if (CheckID == IDAttribShared)
							{
								break;
							}

							IterateElement = IterateElement->NextSiblingElement();
						}
					}
				}

				if (IterateElement != nullptr)
				{
					MyParent = IterateElement->Parent();
				}

				if (MyParent)
				{
					if (OverrideMode == EOverrideMode::replace)
					{
						MyParent->InsertAfterChild(IterateElement, ChildElement->DeepClone(&Original));
					}
					MyParent->DeleteChild(IterateElement);
				}
			}
			else if (OverrideMode == EOverrideMode::add)
			{
				tinyxml2::XMLElement* IterateElement = Original.FirstChildElement(ParentList[0]->Value());
				ParentList.erase(ParentList.begin());
				
				for (auto Element : ParentList)
				{
					if (IterateElement == nullptr)
					{
						break;
					}

					const char* IDAttrib = Element->Attribute("id");
					
					IterateElement = IterateElement->FirstChildElement(Element->Value());
					if (IDAttrib)
					{
						shared_str IDAttribShared = IDAttrib;
						while (IterateElement != nullptr)
						{
							auto CheckID = IterateElement->Attribute("id");
							if (!I_ASSERT_M(CheckID, "XML element %s doesn't contains ID while others does!", Element->Value()))
							{
								IterateElement = nullptr;
							}
							if (CheckID == IDAttribShared)
							{
								break;
							}

							IterateElement = IterateElement->NextSiblingElement();
						}
					}
				}
				if (IterateElement != nullptr)
				{
					IterateElement->InsertEndChild(ChildElement->DeepClone(&Original));
				}
			}
		}
	);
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
