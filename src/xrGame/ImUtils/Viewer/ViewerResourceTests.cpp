#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "../../Level.h"
#include "../../Actor.h"
#include "../../ai_space.h"

namespace ViewerLifecycleDetail
{
bool PrimaryReady();
}

namespace ImUtils::Viewer
{
namespace ViewerResourceTestsDetail
{
constexpr ELevelResource Resources[] =
	{
		ELevelResource::LevelConfig,
		ELevelResource::RenderScene,
		ELevelResource::Collision,
		ELevelResource::AiMap,
		ELevelResource::GameGraph,
		ELevelResource::CrossTable,
		ELevelResource::PatrolPaths,
		ELevelResource::Spawn,
		ELevelResource::StaticParticles,
		ELevelResource::StaticSounds,
		ELevelResource::SoundEnv,
		ELevelResource::Ambience,
		ELevelResource::EnvModifiers,
		ELevelResource::PhysicsWorld,
		ELevelResource::LevelScripts,
		ELevelResource::Hud,
};

enum class EInspectorGroup : u8
{
	Scene,
	Zone,
	Skeleton,
	Selection,
	Text,
	SpatialMask,
	Depth,
	Currents,
};
struct SInspectorEntry
{
	const char* Label;
	EInspectorGroup Group;
	u32 Flag;
};
constexpr SInspectorEntry InspectorEntries[] =
	{
		{"AI paths", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_AI_PATHS},
		{"Game graph", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_G_GRID},
		{"Patrol paths / waypoints", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_W_GRID},
		{"Objects", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_OBJECTS},
		{"Zones", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_ZONES},
		{"Restrictors", EInspectorGroup::Zone, LevelInspector::EZI_RESTR},
		{"Smart terrains", EInspectorGroup::Zone, LevelInspector::EZI_SMART_TERRAIN},
		{"Level changers", EInspectorGroup::Zone, LevelInspector::EZI_LEVEL_CHANGER},
		{"Smart covers", EInspectorGroup::Zone, LevelInspector::EZI_SMART_COVER},
		{"Camp zones", EInspectorGroup::Zone, LevelInspector::EZI_CAMP_ZONE},
		{"Anomaly zones", EInspectorGroup::Zone, LevelInspector::EZI_ANOMALY_ZONE},
		{"Anomaly logic", EInspectorGroup::Zone, LevelInspector::EZI_ANOMAL_ZONE_LOGIC},
		{"Simulation factions", EInspectorGroup::Zone, LevelInspector::EZI_SIM_FACTION},
		{"Skeleton bones", EInspectorGroup::Skeleton, LevelInspector::ESI_BONES},
		{"Bone links", EInspectorGroup::Skeleton, LevelInspector::ESI_BONES_LINKS},
		{"Bone shapes", EInspectorGroup::Skeleton, LevelInspector::ESI_BONES_SHAPES},
		{"Bone vertices", EInspectorGroup::Skeleton, LevelInspector::ESI_BONES_VERTS},
		{"Physics boxes", EInspectorGroup::Skeleton, LevelInspector::ESI_PH_BBOX},
		{"Actor physics", EInspectorGroup::Skeleton, LevelInspector::ESI_ACTOR},
		{"HUD-space primitives", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_HUD},
		{"SOM", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_SOM},
		{"HOM", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_HOM},
		{"CForm boxes", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_CFORM},
		{"All CForm boxes", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_CFORM_ALL},
		{"Level bounds", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_LEVEL_BOUNDS},
		{"Registered spatials", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_SPATIAL_SPACE},
		{"Unregistered spatials", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_SPATIAL_SPACE_ALL},
		{"Object spatial mask", EInspectorGroup::SpatialMask, 1},
		{"Draw selected", EInspectorGroup::Scene, LevelInspector::ESF_DRAW_SELECTION},
		{"Objects##selection", EInspectorGroup::Selection, LevelInspector::ESLF_O},
		{"Zones##selection", EInspectorGroup::Selection, LevelInspector::ESLF_Z},
		{"Waypoints##selection", EInspectorGroup::Selection, LevelInspector::ESLF_WP},
		{"Graph points", EInspectorGroup::Selection, LevelInspector::ESLF_GP},
		{"AI nodes", EInspectorGroup::Selection, LevelInspector::ESLF_LG},
		{"Name##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_LNAME},
		{"Section##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_SNAME},
		{"Visual##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_VNAME},
		{"Class##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_LCNAME},
		{"Position##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_POSITION},
		{"Script##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_SCRIPT},
		{"Actor##inspector_text", EInspectorGroup::Text, LevelInspector::EOI_ACTOR},
		{"Graph and level vertices", EInspectorGroup::Text, LevelInspector::EOI_GVERTEX_LVERTEX},
		{"Custom data", EInspectorGroup::Text, LevelInspector::EOI_INI},
		{"Inventory", EInspectorGroup::Text, LevelInspector::EOI_INVENTORY},
		{"Depth test", EInspectorGroup::Depth, 1},
		{"Show current-level data", EInspectorGroup::Currents, 1},
};

constexpr u32 ResourceSteps = std::size(Resources) * 3;
constexpr u32 BeginCform = ResourceSteps + 1;
constexpr u32 WaitPrimaryCform = BeginCform + 1;
constexpr u32 WaitViewerCform = BeginCform + 3;
constexpr u32 WaitViewerCformDisabled = BeginCform + 4;
constexpr u32 WaitViewerAiMap = BeginCform + 5;
constexpr u32 WaitViewerAiMapDisabled = BeginCform + 6;
constexpr u32 InspectorBegin = BeginCform + 9;
constexpr u32 RestoreResources = InspectorBegin + std::size(InspectorEntries) * 3;
constexpr u32 Finish = RestoreResources + 1;
} // namespace ViewerResourceTestsDetail

int CViewerSession::RunResourceMatrixNow()
{
	if (!IsActive() || ViewerState.Primary || GetLevel() == nullptr)
	{
		Msg("! viewer_resource_matrix: a loaded parallel session is required");
		return 2;
	}

	auto restorePrimary = [this]
	{
		if (Lifecycle.PrimaryInspectorHud == nullptr)
		{
			return;
		}
		LevelInspector& inspector = static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud)->world_prims;
		inspector.m_flags = Lifecycle.PrimaryInspectorSceneFlags;
		inspector.m_zone_flags = Lifecycle.PrimaryInspectorZoneFlags;
		Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)] = Lifecycle.PrimaryInspectorWindowOpen;
		Lifecycle.PrimaryInspectorHud = nullptr;
	};
	auto fail = [this, &restorePrimary](const char* reason)
	{
		Msg("! viewer_resource_matrix: step=%u index=%u control='%s': %s", Lifecycle.ResourceUiStep, Lifecycle.ResourceUiIndex, Lifecycle.Ui.Control, reason);
		restorePrimary();
		ViewerState.SimulationPaused = Lifecycle.ResourceUiWasPaused;
		return 2;
	};
	auto next = [this](u32 step)
	{
		Lifecycle.ResourceUiStep = step;
		Lifecycle.CheckWait = 0;
		return 0;
	};
	auto viewerProbe = [this](const char* control)
	{
		string64 window;
		xr_sprintf(window, "%s##LevelViewer%u", Mode() != nullptr ? Mode()->Name() : "Level Sandbox", Index());
		UiProbeStart(control, window);
	};
	auto openSection = [this](const char* section)
	{
		if (0 == _stricmp(section, "Zones and objects"))
		{
			Lifecycle.ResourceUiOpenSections |= 1u;
		}
		else if (0 == _stricmp(section, "Collision and spatial data"))
		{
			Lifecycle.ResourceUiOpenSections |= 2u;
		}
		else if (0 == _stricmp(section, "Selection"))
		{
			Lifecycle.ResourceUiOpenSections |= 4u;
		}
	};
	auto dumpViewport = [this](const char* filename)
	{
		if (!CViewerRenderer::DumpRTVToBmp(Renderer.SceneTargetView(), filename))
		{
			return false;
		}
		string_path path;
		FS.update_path(path, "$logs$", filename);
		return std::filesystem::exists(Platform::ValidPath(path));
	};
	auto requested = [this](ELevelResource resource)
	{
		return GetLevel()->GetLevelDesc().Resources.test(u32(resource));
	};
	auto validState = [this, &requested](ELevelResource resource, bool expectedRequested)
	{
		const bool actualRequested = requested(resource);
		const EResourceState state = ResourceState(resource);
		if (actualRequested == expectedRequested && state != EResourceState::Failed && (expectedRequested || state == EResourceState::NotLoaded))
		{
			return true;
		}
		Msg("! viewer_resource_matrix: %s expected_requested=%d actual_requested=%d factual=%s", LevelResourceName(resource).data(), expectedRequested, actualRequested, LevelResourceStateName(state).data());
		return false;
	};
	auto inspectorValue = [this](const ViewerResourceTestsDetail::SInspectorEntry& entry)
	{
		switch (entry.Group)
		{
			case ViewerResourceTestsDetail::EInspectorGroup::Scene: return ViewerState.InspectorSceneFlags.test(entry.Flag);
			case ViewerResourceTestsDetail::EInspectorGroup::Zone: return ViewerState.InspectorZoneFlags.test(entry.Flag);
			case ViewerResourceTestsDetail::EInspectorGroup::Skeleton: return ViewerState.InspectorSkeletonFlags.test(entry.Flag);
			case ViewerResourceTestsDetail::EInspectorGroup::Selection: return ViewerState.InspectorSelectionFlags.test(entry.Flag);
			case ViewerResourceTestsDetail::EInspectorGroup::Text: return ViewerState.InspectorTextFlags.test(entry.Flag);
			case ViewerResourceTestsDetail::EInspectorGroup::SpatialMask: return ViewerState.InspectorSpatialMask != 0;
			case ViewerResourceTestsDetail::EInspectorGroup::Depth: return ViewerState.InspectorZBuffer;
			case ViewerResourceTestsDetail::EInspectorGroup::Currents: return ViewerState.InspectorVisibleCurrents;
		}
		return false;
	};

	if (Lifecycle.ResourceUiStep == 0)
	{
		Lifecycle.ResourceUiOriginalResources.assign(GetLevel()->GetLevelDesc().Resources.flags);
		Lifecycle.ResourceUiWasPaused = ViewerState.SimulationPaused;
		Lifecycle.ResourceUiIndex = 0;
		ViewerState.SimulationPaused = true;
		SetInspectorNow("all_off", false);
		return next(1);
	}

	if (Lifecycle.ResourceUiStep <= ViewerResourceTestsDetail::ResourceSteps)
	{
		const u32 step = Lifecycle.ResourceUiStep - 1;
		const u32 index = step / 3;
		const u32 phase = step % 3;
		const ELevelResource resource = ViewerResourceTestsDetail::Resources[index];
		const char* name = LevelResourceName(resource).data();
		Lifecycle.ResourceUiIndex = index;
		if (resource == ELevelResource::PhysicsWorld && (Preset.EditorKind == EViewerEditorKind::OgfPreview || Preset.EditorKind == EViewerEditorKind::MaterialEditor))
		{
			if (requested(resource) || ResourceState(resource) != EResourceState::NotLoaded)
				return fail("a visual-only preview created a physics world");
			if (phase == 0)
				Msg("* [resource-ui] physics remains disabled for visual-only editor=%u", u32(Preset.EditorKind));
			return next(Lifecycle.ResourceUiStep + 1);
		}
		if (phase == 0)
		{
			Lifecycle.ResourceUiRequested = requested(resource);
			viewerProbe(name);
			return next(Lifecycle.ResourceUiStep + 1);
		}
		if (!Lifecycle.Ui.Activated)
		{
			return 0;
		}
		if (ResourceState(resource) == EResourceState::Loading)
		{
			return 0;
		}

		if (phase == 1)
		{
			const bool expected = !Lifecycle.ResourceUiRequested;
			if (!validState(resource, expected))
			{
				return fail("checkbox did not change the requested resource state");
			}
			if (Lifecycle.ResourceUiRequested && ResourceState(resource) != EResourceState::NotLoaded)
			{
				return fail("unload did not reach not_loaded");
			}
			if (resource == ELevelResource::RenderScene && expected && PlayerActor() != nullptr &&
				(PlayerActor()->SpatialComponent == nullptr || PlayerActor()->SpatialComponent->sector == nullptr))
			{
				return 0;
			}
			if (!Lifecycle.ResourceUiRequested && resource == ELevelResource::RenderScene &&
				Preset.Terrain.Kind != Sandbox::ETerrainKind::PrebuiltLevel && ResourceState(resource) != EResourceState::Ready)
			{
				return fail("runtime terrain did not become renderable");
			}
			viewerProbe(name);
			return next(Lifecycle.ResourceUiStep + 1);
		}

		if (!validState(resource, Lifecycle.ResourceUiRequested))
		{
			return fail("checkbox did not restore the requested resource state");
		}
		if (Lifecycle.ResourceUiRequested && resource == ELevelResource::RenderScene &&
			Preset.Terrain.Kind != Sandbox::ETerrainKind::PrebuiltLevel && ResourceState(resource) != EResourceState::Ready)
		{
			return fail("runtime terrain was not restored");
		}
		if (resource == ELevelResource::RenderScene && Lifecycle.ResourceUiRequested && PlayerActor() != nullptr &&
			(PlayerActor()->SpatialComponent == nullptr || PlayerActor()->SpatialComponent->sector == nullptr))
		{
			return 0;
		}
		Msg("* [resource-ui] %s toggled and restored: %s", name, LevelResourceStateName(ResourceState(resource)).data());
		return next(Lifecycle.ResourceUiStep + 1);
	}

	if (Lifecycle.ResourceUiStep >= ViewerResourceTestsDetail::InspectorBegin && Lifecycle.ResourceUiStep < ViewerResourceTestsDetail::RestoreResources)
	{
		const u32 step = Lifecycle.ResourceUiStep - ViewerResourceTestsDetail::InspectorBegin;
		const u32 index = step / 3;
		const u32 phase = step % 3;
		const ViewerResourceTestsDetail::SInspectorEntry& entry = ViewerResourceTestsDetail::InspectorEntries[index];
		Lifecycle.ResourceUiIndex = index;
		if (phase == 0)
		{
			Lifecycle.ResourceUiRequested = inspectorValue(entry);
			viewerProbe(entry.Label);
			return next(Lifecycle.ResourceUiStep + 1);
		}
		if (!Lifecycle.Ui.Activated)
		{
			return 0;
		}
		const bool expected = phase == 1 ? !Lifecycle.ResourceUiRequested : Lifecycle.ResourceUiRequested;
		if (inspectorValue(entry) != expected)
		{
			return fail("inspector checkbox did not reach the expected independent state");
		}
		if (phase == 1)
		{
			if (entry.Group == ViewerResourceTestsDetail::EInspectorGroup::Scene &&
				(entry.Flag == LevelInspector::ESF_DRAW_SPATIAL_SPACE || entry.Flag == LevelInspector::ESF_DRAW_SPATIAL_SPACE_ALL) && expected)
			{
				if (SessionInspector == nullptr || SessionInspector->TestSpatialTreeNodesSubmitted == 0)
				{
					return 0;
				}
				Msg("* [inspector-ui] spatial tree submitted %u nodes, session actor=%p", SessionInspector->TestSpatialTreeNodesSubmitted, PlayerActor());
			}
			viewerProbe(entry.Label);
			return next(Lifecycle.ResourceUiStep + 1);
		}
		if (Lifecycle.ResourceUiStep + 1 == ViewerResourceTestsDetail::RestoreResources)
		{
			Lifecycle.ResourceUiIndex = 0;
		}
		return next(Lifecycle.ResourceUiStep + 1);
	}

	switch (Lifecycle.ResourceUiStep)
	{
		case ViewerResourceTestsDetail::BeginCform:
		{
			SetResourceNow(ELevelResource::Collision, false);
			if (ResourceState(ELevelResource::Collision) != EResourceState::NotLoaded)
			{
				return fail("CFORM degraded test could not unload collision");
			}
			Lifecycle.ResourceUiCollisionRestored = false;
			Lifecycle.PrimaryInspectorHud = nullptr;
			if (ViewerLifecycleDetail::PrimaryReady())
			{
				CCustomHUD* primaryHud = ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryHud : nullptr;
				if (primaryHud == nullptr)
				{
					return fail("primary HUD is unavailable for the CFORM isolation test");
				}
				LevelInspector& primary = static_cast<CHUDManager*>(primaryHud)->world_prims;
				Lifecycle.PrimaryInspectorHud = primaryHud;
				Lifecycle.PrimaryInspectorSceneFlags = primary.m_flags;
				Lifecycle.PrimaryInspectorZoneFlags = primary.m_zone_flags;
				Lifecycle.PrimaryInspectorWindowOpen = Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)];
				Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)] = true;
				UiProbeStart("CForm Tris", "Level Inspector");
				return next(ViewerResourceTestsDetail::WaitPrimaryCform);
			}
			openSection("Collision and spatial data");
			viewerProbe("CForm triangles");
			return next(ViewerResourceTestsDetail::WaitViewerCform);
		}
		case ViewerResourceTestsDetail::WaitPrimaryCform:
		{
			if (!Lifecycle.Ui.Activated)
			{
				return 0;
			}
			const LevelInspector& primary = static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud)->world_prims;
			Msg("* [inspector-ui] primary-click inspector=%p primary-hud=%p manager-hud=%p primary-flags=%08x viewer-flags=%08x", &primary, Lifecycle.PrimaryInspectorHud, ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryHud : nullptr, primary.m_flags.flags, ViewerState.InspectorSceneFlags.flags);
			if (!primary.m_flags.test(LevelInspector::ESF_DRAW_CFORM_TRIS) || ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_CFORM_TRIS))
			{
				return fail("primary CFORM checkbox changed the wrong inspector");
			}
			ImGui::SetWindowPos("Level Inspector", ImVec2(20.f, 40.f), ImGuiCond_Always);
			ImGui::SetWindowSize("Level Inspector", ImVec2(360.f, 600.f), ImGuiCond_Always);
			openSection("Collision and spatial data");
			viewerProbe("CForm triangles");
			return next(ViewerResourceTestsDetail::WaitViewerCform);
		}
		case ViewerResourceTestsDetail::WaitViewerCform:
		{
			if (!Lifecycle.Ui.Activated)
			{
				return 0;
			}
			if (!ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_CFORM_TRIS) || SessionInspector == nullptr)
			{
				return 0;
			}
			if (!Lifecycle.ResourceUiCollisionRestored)
			{
				if (ResourceState(ELevelResource::Collision) != EResourceState::NotLoaded || SessionInspector->TestCformTriangleCallbacks != 0)
				{
					return fail("CFORM without collision did not stay in the empty degraded state");
				}
				SetResourceNow(ELevelResource::Collision, true);
				if (ResourceState(ELevelResource::Collision) == EResourceState::Loading)
				{
					return 0;
				}
				if (ResourceState(ELevelResource::Collision) != EResourceState::Ready)
				{
					return fail("CFORM collision could not be restored while the overlay was active");
				}
				Lifecycle.ResourceUiCollisionRestored = true;
				Lifecycle.CheckWait = 0;
				Msg("* [inspector-ui] CFORM empty-without-collision state passed; collision restored under the active overlay");
				return 0;
			}
			const bool primaryReady = Lifecycle.PrimaryInspectorHud != nullptr;
			const u32 primaryCallbacks = primaryReady ? static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud)->world_prims.TestCformTriangleCallbacks.load(std::memory_order_relaxed) : 1;
			const u32 viewerCallbacks = SessionInspector->TestCformTriangleCallbacks.load(std::memory_order_relaxed);
			if (primaryCallbacks == 0 || viewerCallbacks == 0)
			{
				return 0;
			}
			Msg("* [inspector-ui] CFORM callbacks passed: primary=%u viewer=%u editor=%u", primaryCallbacks, viewerCallbacks, u32(ActivePreset().EditorKind));
			if (!dumpViewport("viewer_cform.bmp"))
			{
				return fail("could not save the CFORM viewport for visual verification");
			}
			viewerProbe("CForm triangles");
			return next(ViewerResourceTestsDetail::WaitViewerCformDisabled);
		}
		case ViewerResourceTestsDetail::WaitViewerCformDisabled:
			if (!Lifecycle.Ui.Activated)
			{
				return 0;
			}
			if (ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_CFORM_TRIS))
			{
				return fail("viewer CFORM checkbox did not disable the overlay");
			}
			restorePrimary();
			SetResourceNow(ELevelResource::AiMap, true);
			viewerProbe("AI-map nodes");
			return next(ViewerResourceTestsDetail::WaitViewerAiMap);
		case ViewerResourceTestsDetail::WaitViewerAiMap:
		{
			if (!Lifecycle.Ui.Activated)
			{
				return 0;
			}
			if (!ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_L_GRID) || SessionInspector == nullptr)
			{
				return 0;
			}
			const ILevelGraph* graph = ai().get_level_graph();
			if (graph != nullptr && graph->has_nodes() && SessionInspector->TestLevelGraphNodesSubmitted == 0)
			{
				return 0;
			}
			Msg("* [inspector-ui] AI-map submitted %u nodes for editor=%u", SessionInspector->TestLevelGraphNodesSubmitted, u32(ActivePreset().EditorKind));
			if (!dumpViewport("viewer_ai_map.bmp"))
			{
				return fail("could not save the AI-map viewport for visual verification");
			}
			viewerProbe("AI-map nodes");
			return next(ViewerResourceTestsDetail::WaitViewerAiMapDisabled);
		}
		case ViewerResourceTestsDetail::WaitViewerAiMapDisabled:
			if (!Lifecycle.Ui.Activated)
			{
				return 0;
			}
			if (ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_L_GRID))
			{
				return fail("viewer AI-map checkbox did not disable the overlay");
			}
			SetInspectorNow("all_off", false);
			openSection("Zones and objects");
			openSection("Selection");
			Lifecycle.ResourceUiIndex = 0;
			return next(ViewerResourceTestsDetail::InspectorBegin);
		case ViewerResourceTestsDetail::RestoreResources:
		{
			if (Lifecycle.ResourceUiIndex >= std::size(ViewerResourceTestsDetail::Resources))
			{
				return next(ViewerResourceTestsDetail::Finish);
			}
			const ELevelResource resource = ViewerResourceTestsDetail::Resources[Lifecycle.ResourceUiIndex];
			const bool original = Lifecycle.ResourceUiOriginalResources.test(u32(resource));
			SetResourceNow(resource, original);
			if (ResourceState(resource) == EResourceState::Loading)
			{
				return 0;
			}
			if (!validState(resource, original))
			{
				return fail("final resource restoration failed");
			}
			++Lifecycle.ResourceUiIndex;
			Lifecycle.CheckWait = 0;
			return 0;
		}
		case ViewerResourceTestsDetail::Finish:
			ViewerState.SimulationPaused = Lifecycle.ResourceUiWasPaused;
			Msg("* viewer_resource_matrix: real UI toggles, primary/viewer CFORM and AI-map rendering -> PASS");
			return 1;
		default:
			return fail("unknown resource UI test stage");
	}
}
} // namespace ImUtils::Viewer
#else
#include "StdAfx.h"
#include "ViewerSession.h"

int ImUtils::Viewer::CViewerSession::RunResourceMatrixNow()
{
	return 2;
}
#endif
