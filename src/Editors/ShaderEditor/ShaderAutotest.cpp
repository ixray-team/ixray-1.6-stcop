#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"

namespace EditorAutotest
{
	static bool CheckLibrary()
	{
		STools->UpdateList(true);
		return STools->Current() && !STools->m_Items->GetItems().empty();
	}

	static bool SwitchLibraries()
	{
		if (STools->m_Tools.size() != aeMaxTools)
		{
			return false;
		}

		for (const auto& [Id, Tool] : STools->m_Tools)
		{
			STools->OnChangeEditor(Tool);
			if (STools->Current() != Tool || Tool->ID() != Id || !CheckLibrary())
			{
				return false;
			}
			const auto Count = STools->m_Items->GetItems().size();
			Msg("[EditorAutotest] %s items=%zu", Tool->ToolsName(), Count);
			if (!CheckLibrary() || Count != STools->m_Items->GetItems().size())
			{
				return false;
			}
		}
		return true;
	}

	bool Run(Mode Tests)
	{
		return Check("Shader.Library", CheckLibrary) && (Tests == Mode::Smoke || Check("Shader.SwitchLibraries", SwitchLibraries));
	}
}
