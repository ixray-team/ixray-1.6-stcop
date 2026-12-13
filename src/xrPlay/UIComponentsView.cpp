#include "UIEditorMain.h"
#include "../xrScripts/stdafx.h"
#include "../xrCore/Components/ComponentOwner.h"

void ComponentsViewDraw()
{
#ifdef DEBUG_DRAW
	GImGUIManager->Windows().Subscribe
	(
		"Components Viewer", ImGuiPriority::Medium,
		[]()
		{
			if (!Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::ComponentsViewer)])
				return;

			ImGui::Begin("Components Debugger", &Engine.External.EditorStates[static_cast<std::uint8_t>(EditorUI::ComponentsViewer)]);

			// Collect component type names first, then draw each type under its owners' locks.
			xr_map<xr_string, size_t> TypeCounts;
			GComponentRegistry->ForEachOwner([&TypeCounts](const IComponentOwner& Owner)
			{
				Owner.ForEachComponent([&TypeCounts](const ObjectComponents::ComponentEntry& Entry)
				{
					++TypeCounts[Entry.Name];
				});
			});

			for (const auto& [TypeName, Count] : TypeCounts)
			{
				string512 Label;
				xr_sprintf(Label, "%s (%zu)###%s", TypeName.c_str(), Count, TypeName.c_str());
				if (!ImGui::CollapsingHeader(Label))
				{
					continue;
				}

				GComponentRegistry->ForEachOwner([&TypeName](const IComponentOwner& Owner)
				{
					Owner.ForEachComponent([&TypeName, &Owner](const ObjectComponents::ComponentEntry& Entry)
					{
						if (TypeName != Entry.Name)
						{
							return;
						}

						ImGui::PushID(Entry.Component);
						ImGui::Separator();
						ImGui::Text("Owner: %p", static_cast<const void*>(&Owner));
						if (ObjectComponents::DebugDrawFn Draw = ObjectComponents::FindDebugDraw(Entry.Name))
						{
							Draw(Entry.Component);
						}
						ImGui::PopID();
					});
				});
			}

			ImGui::End();
		}
	);
#endif
}
