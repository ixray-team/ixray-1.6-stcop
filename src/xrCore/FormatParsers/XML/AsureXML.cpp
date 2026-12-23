#include "stdafx.h"
#include "AsureXML.h"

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

void CXMLOverride::ApplyNewNode(tinyxml2::XMLNode* Parent, tinyxml2::XMLElement* Inner)
{
	if (Parent->ToElement() == nullptr)
	{
		R_ASSERT2(Parent->ToElement(), "TinyXML does not support using XmlNode as a container!");
		return;
	}

	tinyxml2::XMLElement* NewNode = Parent->ToElement()->InsertNewChildElement(Inner->Value());

	// Reg attribs
	tinyxml2::XMLAttribute* Attribs = const_cast<tinyxml2::XMLAttribute*>(Inner->FirstAttribute());
	while (Attribs != nullptr)
	{
		NewNode->SetAttribute(Attribs->Name(), Attribs->Value());
		Attribs = const_cast<tinyxml2::XMLAttribute*>(Attribs->Next());
	}

	// Setup text block
	if (Inner->GetText() != nullptr)
	{
		NewNode->SetText(Inner->GetText());
	}

	// Parse childs
	tinyxml2::XMLElement* ChildIter = Inner->FirstChildElement();

	while (ChildIter != nullptr)
	{
		ApplyNewNode(NewNode, ChildIter);
		ChildIter = ChildIter->NextSiblingElement();
	}
}

// Address element siblings by zero-based position. Comments and indentation do not count.
bool CXMLOverride::ApplyOrdered(tinyxml2::XMLElement* Parent, const tinyxml2::XMLElement* Patch) const
{
	if (!Parent || !Patch || xr_strcmp(Parent->Name(), Patch->Name()))
	{
		return false;
	}

	for (auto* Change = Patch->FirstChildElement(); Change; Change = Change->NextSiblingElement())
	{
		unsigned Position = 0;
		if (Change->QueryUnsignedAttribute("override_at", &Position) != tinyxml2::XML_SUCCESS)
		{
			return false;
		}

		auto* Current = Parent->FirstChildElement();
		tinyxml2::XMLElement* Previous = nullptr;
		for (unsigned Index = 0; Index < Position; ++Index)
		{
			if (!Current)
			{
				return false;
			}
			Previous = Current;
			Current = Current->NextSiblingElement();
		}

		const bool Add = Change->Attribute("override", "add") != nullptr;
		if (!Add)
		{
			const char* Id = Change->Attribute("id");
			if (!Current || xr_strcmp(Current->Name(), Change->Name()) || (Id && !Current->Attribute("id", Id)))
			{
				return false;
			}
			if (!Change->Attribute("override"))
			{
				if (!ApplyOrdered(Current, Change))
				{
					return false;
				}
				continue;
			}
			if (Change->Attribute("override", "remove"))
			{
				Parent->DeleteChild(Current);
				continue;
			}
			if (!Change->Attribute("override", "replace"))
			{
				return false;
			}
		}

		auto* Node = Change->DeepClone(Parent->GetDocument())->ToElement();
		Node->DeleteAttribute("override_at");
		Node->DeleteAttribute("override");
		if (Previous)
		{
			Parent->InsertAfterChild(Previous, Node);
		}
		else
		{
			Parent->InsertFirstChild(Node);
		}
		if (!Add)
		{
			Parent->DeleteChild(Current);
		}
	}
	return true;
}

void CXMLOverride::GenerateNewDoc(tinyxml2::XMLDocument& Original, tinyxml2::XMLDocument& Modif) {
	tinyxml2::XMLElement* ModifElement = Modif.FirstChildElement();
	xr_vector<tinyxml2::XMLElement*> ParentList;

	// Обработка корневого элемента отдельно
	tinyxml2::XMLElement* OriginalRoot = Original.RootElement();
	if (ModifElement != nullptr && OriginalRoot != nullptr)
	{
		EOverrideMode OverrideMode = GetOverrideMode(ModifElement); // Получение режима переопределения для корневого элемента
		if (OverrideMode != EOverrideMode::none)
		{
			if (OverrideMode == EOverrideMode::remove)
			{
				Original.DeleteChild(OriginalRoot);
				return;
			}
			else if (OverrideMode == EOverrideMode::replace)
			{
				Original.DeleteChild(OriginalRoot);
				Original.InsertFirstChild(ModifElement->DeepClone(&Original));
				return;
			}
			else if (OverrideMode == EOverrideMode::add)
			{
				// Корневой элемент не может быть добавлен в существующий XML, пропускаем
			}
		}
	}

	IterateElement
	(
		ModifElement ? ModifElement->FirstChildElement() : nullptr,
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
						while (IterateElement != nullptr && !IterateElement->Attribute("id", IDAttrib))
						{
							IterateElement = IterateElement->NextSiblingElement(Element->Value());
						}
					}
				}

				if (IterateElement != nullptr)
				{
					MyParent = IterateElement->Parent();
				}

				if (MyParent != nullptr)
				{
					size_t NodeCount = MyParent->ChildElementCount();
					MyParent->DeleteChild(IterateElement);

					if (OverrideMode == EOverrideMode::replace)
					{
						ApplyNewNode(MyParent, ChildElement);
						VERIFY(NodeCount == MyParent->ChildElementCount());
					}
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
						while (IterateElement != nullptr && !IterateElement->Attribute("id", IDAttrib))
						{
							IterateElement = IterateElement->NextSiblingElement(Element->Value());
						}
					}
				}
				if (IterateElement != nullptr)
				{
					ApplyNewNode(IterateElement, ChildElement);
				}
			}
		}
	);
}

FS_FileSet CXMLOverride::GetModifFiles(const char* Path, const char* File)
{
	static xr_string_map<xr_string, FS_FileSet> HashDataAddons;

	xr_path OrigXML = File;
	xr_string ValidFileName = OrigXML.xfilename();
	ValidFileName = ValidFileName.substr(0, ValidFileName.length() - OrigXML.extension().generic_string().length());

	xr_string AddPath = OrigXML.parent_path().generic_string().c_str();
	std::replace(AddPath.begin(), AddPath.end(), '/', '\\');

	xr_string ModifPathMask = xr_string("mod_") + ValidFileName + "_*" + OrigXML.extension().generic_string().c_str();
	ModifPathMask = AddPath + "\\" + ModifPathMask;

	if (HashDataAddons.contains(ModifPathMask))
	{
		return HashDataAddons[ModifPathMask];
	}

	FS_FileSet& ModifyList = HashDataAddons[ModifPathMask];
	FS.file_list(ModifyList, _game_config_, FS_ListFiles, ModifPathMask.c_str());

	return ModifyList;
}
