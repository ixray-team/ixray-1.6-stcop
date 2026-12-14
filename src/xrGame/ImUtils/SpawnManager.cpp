#include "StdAfx.h"
#include "../Level.h"
#include "../xrServer.h"
#include "../GamePersistent.h"
#include "../game_cl_single.h"
#include "../alife_simulator.h"
#include "../alife_time_manager.h"
#include "../ai_object_location.h"
#include "../HUDManager.h"
#include "../ui/UIInventoryUtilities.h"
#include "../ui/UICellItem.h"
#include "../ui/UIDragDropListEx.h"
#include "../WeaponMagazinedWGrenade.h"

#include "ai_space.h"
#include "ImUtils.h"
#include "../../xrEngine/xr_input.h"
#include "Actor.h"
#include "game_news.h"
#include "script_sound.h"
#include "../../xrCore/xr_ini.h"
#include "../../xrUI/Widgets/UI3dStatic.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../Include/xrRender/UIShader.h"
#include "../Weapons/WeaponBoneVisibility.h"
#include "../SquadSpawn.h"
#include "../HudAmmoClass.h"

class SpawnManagerIconViews final
{
public:
	SpawnManagerIconViews() = default;
	~SpawnManagerIconViews() = default;

	void Clear()
	{
		Icons.clear();
	}

	void BeginFrame(bool IsEnabled)
	{
		for (auto It = Icons.begin(); It != Icons.end();)
		{
			if (!IsEnabled || It->second.LastFrame + 1 < Device.dwFrame)
			{
				It = Icons.erase(It);
			}
			else
			{
				++It;
			}
		}
	}

	CUI3dStatic* Get(LPCSTR SectionName)
	{
		auto [It, IsNew] = Icons.try_emplace(SectionName);
		auto& Entry = It->second;
		Entry.LastFrame = Device.dwFrame;
		if (IsNew)
		{
			const bool IsWeapon = pSettings->line_exist(SectionName, "class") && g_pClsidManager->is_weapon(pSettings->r_clsid(SectionName, "class"));
			xr_vector<shared_str> InstalledSections;
			LPCSTR WorldVisual = READ_IF_EXISTS(pSettings, r_string, SectionName, "visual", nullptr);
			if (IsWeapon)
			{
				InstalledSections = WeaponBoneVisibility::GetDefaultUpgradeSections(SectionName);
				for (const auto& Parameters : InstalledSections)
				{
					LPCSTR UpgradeVisual = WeaponBoneVisibility::ReadString(Parameters.c_str(), "visual");
					if (*UpgradeVisual)
					{
						WorldVisual = UpgradeVisual;
					}
				}
			}
			LPCSTR Visual = READ_IF_EXISTS(pSettings, r_string, SectionName, "3d_static_visual_name", WorldVisual);
			Entry.Icon = xr_make_unique<CUI3dStatic>();
			Entry.Icon->SetIconVisual(Visual);
			if (IRenderVisual* IconVisual = Entry.Icon->GetVisual())
			{
				if (IsWeapon)
				{
					WeaponBoneVisibility::ConfigureDefault(*IconVisual->dcast_PKinematics(), SectionName, InstalledSections);
					Entry.Icon->CaptureIconBones();
				}
			}
			else
			{
				Entry.Icon.reset();
			}
		}
		if (Entry.Icon)
		{
			Fvector Rotation = READ_IF_EXISTS(pSettings, r_fvector3, SectionName, "3d_static_rotate", Fvector().set(0.0f, 0.0f, 0.0f));
			Rotation.mul(M_PI / 180.0f);
			Entry.Icon->SetXYZ(Rotation);
			Entry.Icon->SetScaleFactor(READ_IF_EXISTS(pSettings, r_float, SectionName, "3d_static_scale", 1.0f));
			Entry.Icon->SetIconOffset(READ_IF_EXISTS(pSettings, r_fvector2, SectionName, "3d_static_offset", Fvector2().set(0.0f, 0.0f)));
		}
		return Entry.Icon.get();
	}

private:
	struct IconEntry
	{
		xr_unique_ptr<CUI3dStatic> Icon;
		u32 LastFrame = 0;
	};

	xr_map<xr_string, IconEntry> Icons;
};

struct SpawnManagerIconDrawData
{
	CUI3dStatic* Icon;
	ImVec2 Position;
	ImVec2 Size;
};

static void SpawnManagerDrawIcon(const ImDrawList*, const ImDrawCmd* Command)
{
	const auto& Data = *static_cast<const SpawnManagerIconDrawData*>(Command->UserCallbackData);
	const ImVec2 Origin = ImGui::GetMainViewport()->Pos;
	const float ScaleX = UI().ClientToScreenScaledX(1.0f);
	const float ScaleY = UI().ClientToScreenScaledY(1.0f);
	Data.Icon->SetWndPos(Fvector2().set((Data.Position.x - Origin.x) / ScaleX, (Data.Position.y - Origin.y) / ScaleY));
	Data.Icon->SetWndSize(Fvector2().set(Data.Size.x / ScaleX, Data.Size.y / ScaleY));
	Frect Clip;
	Clip.set((Command->ClipRect.x - Origin.x) / ScaleX, (Command->ClipRect.y - Origin.y) / ScaleY, (Command->ClipRect.z - Origin.x) / ScaleX, (Command->ClipRect.w - Origin.y) / ScaleY);
	Device.m_pRender->InvalidateRenderCache();
	UI().PushScissor(Clip);
	Data.Icon->Draw();
	UI().PopScissor();
}

class SpawnManagerWeaponHover final
{
public:
	void Update(const CUICellItem& Cell)
	{
		const u32 Frame = Device.dwFrame;
		if (Frame - ActiveFrame.load(std::memory_order_relaxed) > 1)
		{
			return;
		}

		xrCriticalSectionGuard Guard(&Lock);
		HoverFrame = Frame;
		CompatibleSections.clear();

		if (CUIDragDropListEx::m_drag_item || !Cell.IsOwnerListValid() || !Cell.HasValidInventoryBinding())
		{
			return;
		}

		auto* Item = static_cast<PIItem>(Cell.m_pData);
		CWeapon* Weapon = Item->cast_weapon();
		if (!Weapon || Item->cast_weapon_binoculars() || Item->cast_weapon_knife())
		{
			return;
		}

		const auto& Ammo = Weapon->getAmmoTypes();
		CompatibleSections.assign(Ammo.begin(), Ammo.end());
		if (Item->cast_weapon_magazined_w_grenade() && (Weapon->IsGrenadeLauncherAttached() || Weapon->GrenadeLauncherAttachable()))
		{
			const auto& Grenades = Weapon->getAmmoTypes(true);
			CompatibleSections.insert(CompatibleSections.end(), Grenades.begin(), Grenades.end());
		}

		if (Item->cast_weapon_magazined())
		{
			if (Weapon->ScopeAttachable())
			{
				for (const shared_str& Scope : Weapon->m_scopes)
				{
					CompatibleSections.push_back(Weapon->GetScopeAddonSection(Scope));
				}
			}

			if (Weapon->SilencerAttachable())
			{
				CompatibleSections.push_back(Weapon->GetSilencerName());
			}

			if (Weapon->GrenadeLauncherAttachable())
			{
				CompatibleSections.push_back(Weapon->GetGrenadeLauncherName());
			}
		}
	}

	// Inventory UI updates can run concurrently with the ImGui render callback.
	void Read(bool IsActive, xr_vector<shared_str>& Sections)
	{
		const u32 Frame = Device.dwFrame;
		ActiveFrame.store(IsActive ? Frame : Frame - 2, std::memory_order_relaxed);
		Sections.clear();

		if (IsActive)
		{
			xrCriticalSectionGuard Guard(&Lock);
			// Render can run before the inventory update for this frame.
			if (Frame - HoverFrame <= 1)
			{
				Sections.assign(CompatibleSections.begin(), CompatibleSections.end());
			}
		}
	}

	void Clear()
	{
		const u32 InactiveFrame = Device.dwFrame - 2;
		ActiveFrame.store(InactiveFrame, std::memory_order_relaxed);
		xrCriticalSectionGuard Guard(&Lock);
		HoverFrame = InactiveFrame;
		CompatibleSections.clear();
	}

private:
	std::atomic<u32> ActiveFrame = u32(-2);
	xrCriticalSection Lock;
	u32 HoverFrame = u32(-2);
	xr_vector<shared_str> CompatibleSections;
};

using Section = xr_vector<xr_pair<xr_string_view, CInifile::Sect*>>;
struct SectionData
{
	Section Sorted{};
	Section Unsorted{};
	xr_vector<CInifile::Sect*> BulkSpawn;

	void clear()
	{
		Sorted.clear();
		Unsorted.clear();
		BulkSpawn.clear();
	}
};

struct
{
	// weapon tab
	bool sort_by_grenade_launcher{};
	bool sort_by_scope_status{};
	bool sort_by_silencer_status{};

	bool sort_by_max_cost{};
	bool weapon_sort_by_max_hit_power{};
	bool weapon_sort_by_max_fire_distance{};
	bool sort_by_min_cost{};
	bool weapon_sort_by_min_hit_power{};
	bool weapon_sort_by_min_fire_distance{};
	bool spawn_on_level{};
	bool SpawnEquipped = false;
	bool SpawnWithLooseAddons = false;
	bool render_as_table{ true };
	bool Use3DIcons = false;
	bool IconSettingsInitialized = false;
	SpawnManagerIconViews IconCache;
	SpawnManagerWeaponHover WeaponHover;
	xr_vector<shared_str> HighlightedSections;
	string16 spawn_count{};
	// weapon tab

	SectionData WeaponsSections = {};
	SectionData ItemsSections = {};
	SectionData ItemsUsedSections = {};
	SectionData DevicesSections = {};
	SectionData AmmoSections = {};
	SectionData OutfitSections = {};
	SectionData AddonSections = {};
	SectionData ArtefactSections = {};
	SectionData MpStuffSections = {};

	Section NpcList{};
	SectionData Squads{};
	Section Monsters{};
	Section Vehicles{};
	Section DynamicObjects{};
	Section Explosives{};
	Section Anomalies{};
	Section Others{};

	CScriptSound* sound_tip;
	string_path sound_tip_path{};
	bool legacyNewsMode{false};
	bool SpawnAsSquad{false};
} imgui_spawn_manager;


static void SectionStatistics(const SectionData& sections) {
	size_t total = sections.Sorted.size() + sections.Unsorted.size();
	ImGui::Text("Total sections count: %zu", total);
	ImGui::Text("Total sections count (can be sorted): %zu", sections.Sorted.size());
	ImGui::Text("Total sections count (can't be sorted): %zu", sections.Unsorted.size());
	ImGui::Separator();
}

float SpawnManager_ParseHitPower(const shared_str& hit_str);
void SpawnManager_RenderTooltip(CInifile::Sect* section);
bool SpawnManager_RenderButtonOrImage(CInifile::Sect* section, const char* imname);
void SpawnManager_HandleButtonPress(CInifile::Sect* section);
void SpawnManager_ProcessSections(const Section& sections, size_t& number_imgui);
Section FilterSectionsWithSearch(const Section& sections, const char* searchBuffer);
static void RenderBulkSpawn(const SectionData& Group);
static void RenderOutfitSections();

void SpawnManagerNotifyHoveredCell(const CUICellItem& Cell)
{
	imgui_spawn_manager.WeaponHover.Update(Cell);
}

void DestroySpawnManagerWindow()
{
	imgui_spawn_manager.WeaponHover.Clear();
	imgui_spawn_manager.HighlightedSections.clear();
	imgui_spawn_manager.IconCache.Clear();
	imgui_spawn_manager.WeaponsSections.clear();
	imgui_spawn_manager.ItemsSections.clear();
	imgui_spawn_manager.ItemsUsedSections.clear();
	imgui_spawn_manager.DevicesSections.clear();
	imgui_spawn_manager.AmmoSections.clear();
	imgui_spawn_manager.OutfitSections.clear();
	imgui_spawn_manager.AddonSections.clear();
	imgui_spawn_manager.ArtefactSections.clear();
	imgui_spawn_manager.MpStuffSections.clear();

	imgui_spawn_manager.NpcList.clear();
	imgui_spawn_manager.Squads.clear();
	imgui_spawn_manager.Monsters.clear();
	imgui_spawn_manager.Vehicles.clear();
	imgui_spawn_manager.DynamicObjects.clear();
	imgui_spawn_manager.Explosives.clear();
	imgui_spawn_manager.Anomalies.clear();
	imgui_spawn_manager.Others.clear();
}

static bool IsFakeInventorySection(CInifile::Sect& Section)
{
	const char* Name = Section.Name.c_str();
	return Section.line_exist("inv_grid_width") && pSettings->r_u32(Name, "inv_grid_width") == 0
		&& Section.line_exist("inv_grid_height") && pSettings->r_u32(Name, "inv_grid_height") == 0;
}

static bool IsSpawnableInventorySection(CInifile::Sect& Item)
{
	return Item.line_exist("cost") && Item.line_exist("inv_weight") && Item.line_exist("inv_name")
		&& Item.line_exist("inv_name_short") && Item.line_exist("immunities_sect") && !IsFakeInventorySection(Item);
}

static void InitBulkSpawnSections(SectionData& Group)
{
	Group.BulkSpawn.clear();
	for (const Section* List : {&Group.Sorted, &Group.Unsorted})
	{
		for (const auto& Entry : *List)
		{
			auto* Item = Entry.second;
			if (IsSpawnableInventorySection(*Item))
			{
				Group.BulkSpawn.push_back(Item);
			}
		}
	}
}

void InitSections()
{
	if (g_pClsidManager == nullptr)
	{
		R_ASSERT2(false, "! clsid manager uninitialized!");
		return;
	}

	if (!imgui_spawn_manager.IconSettingsInitialized)
	{
		imgui_spawn_manager.Use3DIcons = EngineExternal()[EEngineExternalGame::Enable3DIcons];
		imgui_spawn_manager.IconSettingsInitialized = true;
	}

	CUIXml xml_test;
	xml_test.Load(CONFIG_PATH, UI_PATH, "maingame_pda_msg.xml");
	imgui_spawn_manager.legacyNewsMode = !xml_test.NavigateToNode("caption_static");

	string_path	file_path;
	FS.update_path(file_path, _game_config_, "misc\\script_sound.ltx");
	CInifile ini(file_path);

	if (ini.line_exist("pda_tips", "path") == 1)
	{
		ZeroMemory(file_path, sizeof(file_path));
		const char* pSoundRelativeName = ini.r_string("pda_tips", "path");

		string128 with_format_name{};
		xr_sprintf(with_format_name, sizeof(with_format_name), "%s.ogg", pSoundRelativeName);


		if (FS.exist(_game_sounds_, with_format_name))
		{
		    memcpy(imgui_spawn_manager.sound_tip_path, pSoundRelativeName, strlen(pSoundRelativeName) + 1);
		}
	}
	else
	{
		string128 sndName = "device\\pda\\pda_tip";
		memcpy(imgui_spawn_manager.sound_tip_path, sndName, sizeof(sndName));
	}

	//xr_set<xr_string> classes = {};
	CInifile::Root& sections = pSettings->sections();
	for (CInifile::Sect& sect : sections)
	{
		xr_string_view name = sect.Name.c_str();

		if (name.empty())
			continue;

		if (!sect.line_exist("class"))
			continue;

		CLASS_ID classId = pSettings->r_clsid(name.data(), "class");

		if (sect.line_exist("visual"))
		{
			xr_string_view visual = pSettings->r_string(name.data(), "visual");
			shared_str full_path;

			if (visual.find(".ogf") == xr_string_view::npos)
			{
				full_path.printf("%s%s%s", FS.get_path(_game_meshes_)->m_Path, visual.data(), ".ogf");
			}
			else {
				full_path.printf("%s%s", FS.get_path(_game_meshes_)->m_Path, visual.data());
			}
			xr_strlwr(full_path);
			if (!FS.exist(full_path.c_str()))
			{
				Msg("! SpawnManager: failed to spawn [%s] visual not found: %s", name.data(), full_path.c_str());
				continue;
			}
		}

		bool isInvItem = sect.line_exist("cost") && sect.line_exist("inv_weight") && !IsFakeInventorySection(sect);

		size_t mp_index = name.find("mp_");
		if (g_pClsidManager->is_mp_stuff(classId) || (mp_index != xr_string_view::npos && mp_index == 0))
		{
			if (isInvItem)
			{
				imgui_spawn_manager.MpStuffSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.MpStuffSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_weapon(classId))
		{
			bool isValidSect = true;
			if (sect.line_exist("parent_section"))
			{
				const char* parentSection = pSettings->r_string(name.data(), "parent_section");
				isValidSect = parentSection != nullptr && *parentSection != '\0' && strcmp(parentSection, name.data()) == 0;
			}
			if (isInvItem && isValidSect)
			{
				imgui_spawn_manager.WeaponsSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.WeaponsSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_item(classId))
		{
			if (!sect.line_exist("immunities_sect"))
				continue;

			if (isInvItem)
			{
				imgui_spawn_manager.ItemsSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.ItemsSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_item_used(classId))
		{
			if (!sect.line_exist("immunities_sect"))
				continue;

			if (isInvItem)
			{
				imgui_spawn_manager.ItemsUsedSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.ItemsUsedSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_device(classId))
		{
			if (!sect.line_exist("immunities_sect"))
				continue;

			if (isInvItem)
			{
				imgui_spawn_manager.DevicesSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.DevicesSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_ammo(classId))
		{
			if (isInvItem)
			{
				imgui_spawn_manager.AmmoSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.AmmoSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_outfit(classId))
		{
			if (isInvItem)
			{
				imgui_spawn_manager.OutfitSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.OutfitSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_addon(classId))
		{
			if (isInvItem)
			{
				imgui_spawn_manager.AddonSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.AddonSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_artefact(classId))
		{
			if (isInvItem)
			{
				imgui_spawn_manager.ArtefactSections.Sorted.push_back({ name, &sect });
			}
			else
			{
				imgui_spawn_manager.ArtefactSections.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_npc(classId))
		{
			imgui_spawn_manager.NpcList.push_back({ name, &sect });
		}
		else if (g_pClsidManager->is_squad(classId))
		{
			if (!SquadSpawn::IsSquadSection(sect.Name.c_str()))
			{
				imgui_spawn_manager.Squads.Unsorted.push_back({ name, &sect });
			}
		}
		else if (g_pClsidManager->is_monster(classId))
		{
			imgui_spawn_manager.Monsters.push_back({ name, &sect });
		}
		else if (g_pClsidManager->is_anomaly(classId))
		{
			imgui_spawn_manager.Anomalies.push_back({ name, &sect });
		}
		else if (g_pClsidManager->is_vehicle(classId))
		{
			imgui_spawn_manager.Vehicles.push_back({ name, &sect });
		}
		else if (g_pClsidManager->is_dynamic_object(classId))
		{
			imgui_spawn_manager.DynamicObjects.push_back({ name, &sect });
		}
		else if (g_pClsidManager->is_explo(classId))
		{
			imgui_spawn_manager.Explosives.push_back({ name, &sect });
		}
		else {
			//string32 temp; CLSID2TEXT(classId, temp);
			//classes.insert(temp);

			imgui_spawn_manager.Others.push_back({ name, &sect });
		}
	}

	InitBulkSpawnSections(imgui_spawn_manager.ItemsUsedSections);
	InitBulkSpawnSections(imgui_spawn_manager.DevicesSections);
	InitBulkSpawnSections(imgui_spawn_manager.ItemsSections);
	InitBulkSpawnSections(imgui_spawn_manager.WeaponsSections);
	InitBulkSpawnSections(imgui_spawn_manager.AmmoSections);
	InitBulkSpawnSections(imgui_spawn_manager.AddonSections);
	InitBulkSpawnSections(imgui_spawn_manager.OutfitSections);
	InitBulkSpawnSections(imgui_spawn_manager.ArtefactSections);

	xr_vector<CInifile::Sect*> SquadSections;
	SquadSpawn::CollectSections(SquadSections);
	for (CInifile::Sect* Squad : SquadSections)
	{
		imgui_spawn_manager.Squads.Sorted.push_back({ Squad->Name.c_str(), Squad });
	}
}

void RenderSpawnManagerWindow()
{
	const bool IsOpen = Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_SpawnManager)];
	const bool IsActive = IsOpen && g_pGameLevel && g_pGameLevel->bReady && g_pGameLevel->CurrentEntity()
		&& Level().game_configured && (!IsGameTypeSingle() || g_actor) && g_pClsidManager && ai().get_alife();
	imgui_spawn_manager.WeaponHover.Read(IsActive, imgui_spawn_manager.HighlightedSections);
	imgui_spawn_manager.IconCache.BeginFrame(imgui_spawn_manager.Use3DIcons && IsActive);
	if (!IsActive)
	{
		return;
	}

	if (imgui_spawn_manager.sound_tip == nullptr)
	{
		imgui_spawn_manager.sound_tip = new CScriptSound(imgui_spawn_manager.sound_tip_path);
		imgui_spawn_manager.sound_tip->SetVolume(0.8f);
	}

	auto maxSortCost = [](Section& collection)
		{
			std::sort(collection.begin(), collection.end(), [](const auto& pair_left, const auto& pair_right)->bool
				{
					if (pair_left.second && pair_right.second)
					{
						const char* pLeftName = pair_left.first.data();
						const char* pRightName = pair_right.first.data();

						float cost_left{};
						float cost_right{};

						if (pSettings->line_exist(pLeftName, "cost"))
						{
							cost_left = pSettings->r_float(pLeftName, "cost");
						}

						if (pSettings->line_exist(pRightName, "cost"))
						{
							cost_right = pSettings->r_float(pRightName, "cost");
						}

						return cost_left > cost_right;
					}

					return false;
				});
		};

	auto minSortCost = [](Section& collection)
		{
			std::sort(collection.begin(), collection.end(), [](const auto& pair_left, const auto& pair_right) -> bool
				{
					if (pair_left.second && pair_right.second)
					{
						const char* pLeftName = pair_left.first.data();
						const char* pRightName = pair_right.first.data();

						float value_left{};
						float value_right{};

						if (pSettings->line_exist(pLeftName, "cost"))
						{
							value_left = pSettings->r_float(pLeftName, "cost");
						}

						if (pSettings->line_exist(pRightName, "cost"))
						{
							value_right = pSettings->r_float(pRightName, "cost");
						}

						return value_left < value_right;
					}

					return false;
				});
		};

	ImGui::PushStyleColor(ImGuiCol_WindowBg, ImVec4(0.0f, 0.0f, 0.0f, kGeneralAlphaLevelForImGuiWindows));
	if (ImGui::Begin("Spawn Manager", &Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_SpawnManager)], ImGuiWindowFlags_AlwaysAutoResize))
	{
		if (ImGui::Checkbox("spawn on Level", &imgui_spawn_manager.spawn_on_level))
		{
		}
		ImGui::SetItemTooltip("if this checkbox is enabled that means it will spawn on level not in inventory");

		if (ImGui::Checkbox("View as Table", &imgui_spawn_manager.render_as_table))
		{
		}
		ImGui::SetItemTooltip("If this checkbox is enabled the content in the window will be rendered as table otherwise it is a list view");

		ImGui::Checkbox("3D icons", &imgui_spawn_manager.Use3DIcons);
		ImGui::SetItemTooltip("Use inventory 3D icon settings. Unavailable models use the regular icon. Defaults to Enable3DIcons; can be changed independently.");
		Render3DIconLightingControls();

		ImGui::InputText("count##IT_InGameSpawnManager", imgui_spawn_manager.spawn_count, IM_ARRAYSIZE(imgui_spawn_manager.spawn_count));
		ImGui::SetItemTooltip("How many items to spawn by one click, from 1 to specified number by user input");

		if (ImGui::Checkbox("sort by max cost##CheckBox_InGameSpawnManager", &imgui_spawn_manager.sort_by_max_cost))
		{
			imgui_spawn_manager.sort_by_min_cost = false;
		}
		ImGui::SetItemTooltip("Sorts items by maximum cost field that defined in weapon section in ltx file");

		if (ImGui::Checkbox("sort by min cost##CheckBox_InGameSpawnManager", &imgui_spawn_manager.sort_by_min_cost))
		{
			imgui_spawn_manager.sort_by_max_cost = false;
		}
		ImGui::SetItemTooltip("Sorts items by minimal cost field that defined in weapon section in ltx file");

		ImGui::Separator();

		if (ImGui::BeginTabBar("##TabBar_InGameSpawnManager"))
		{
			if (ImGui::BeginTabItem("Inventory Stuff"))
			{
				if (ImGui::BeginTabBar("##TabBarItems_InGameSpawnManager"))
				{
					if (ImGui::BeginTabItem("Used"))
					{
						size_t number_imgui{};
						SectionStatistics(imgui_spawn_manager.ItemsUsedSections);
						RenderBulkSpawn(imgui_spawn_manager.ItemsUsedSections);
						
						static string128 searchBuffer = "";
						ImGui::InputText("Search##Used", searchBuffer, IM_ARRAYSIZE(searchBuffer));

						Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.ItemsUsedSections.Sorted, searchBuffer);
						SpawnManager_ProcessSections(filteredList, number_imgui);

						if (imgui_spawn_manager.sort_by_max_cost)
						{
							maxSortCost(imgui_spawn_manager.ItemsUsedSections.Sorted);
						}
						else if (imgui_spawn_manager.sort_by_min_cost)
						{
							minSortCost(imgui_spawn_manager.ItemsUsedSections.Sorted);
						}

						if (imgui_spawn_manager.ItemsUsedSections.Unsorted.size() > 0)
						{
							ImGui::SeparatorText("Unsorted");
							SpawnManager_ProcessSections(imgui_spawn_manager.ItemsUsedSections.Unsorted, number_imgui);
						}

						ImGui::EndTabItem();
					}

					if (ImGui::BeginTabItem("Devices"))
					{
						size_t number_imgui{};
						SectionStatistics(imgui_spawn_manager.DevicesSections);
						RenderBulkSpawn(imgui_spawn_manager.DevicesSections);

						static string128 searchBuffer = "";
						ImGui::InputText("Search##Devices", searchBuffer, IM_ARRAYSIZE(searchBuffer));

						Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.DevicesSections.Sorted, searchBuffer);
						SpawnManager_ProcessSections(filteredList, number_imgui);

						if (imgui_spawn_manager.sort_by_max_cost)
						{
							maxSortCost(imgui_spawn_manager.DevicesSections.Sorted);
						}
						else if (imgui_spawn_manager.sort_by_min_cost)
						{
							minSortCost(imgui_spawn_manager.DevicesSections.Sorted);
						}

						if (imgui_spawn_manager.DevicesSections.Unsorted.size() > 0)
						{
							ImGui::SeparatorText("Unsorted");
							SpawnManager_ProcessSections(imgui_spawn_manager.DevicesSections.Unsorted, number_imgui);
						}

						ImGui::EndTabItem();
					}

					if (ImGui::BeginTabItem("Items"))
					{
						size_t number_imgui{};
						SectionStatistics(imgui_spawn_manager.ItemsSections);
						RenderBulkSpawn(imgui_spawn_manager.ItemsSections);

						static string128 searchBuffer = "";
						ImGui::InputText("Search##Items", searchBuffer, IM_ARRAYSIZE(searchBuffer));

						Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.ItemsSections.Sorted, searchBuffer);
						SpawnManager_ProcessSections(filteredList, number_imgui);

						if (imgui_spawn_manager.sort_by_max_cost)
						{
							maxSortCost(imgui_spawn_manager.ItemsSections.Sorted);
						}
						else if (imgui_spawn_manager.sort_by_min_cost)
						{
							minSortCost(imgui_spawn_manager.ItemsSections.Sorted);
						}

						if (imgui_spawn_manager.ItemsSections.Unsorted.size() > 0)
						{
							ImGui::SeparatorText("Unsorted");
							SpawnManager_ProcessSections(imgui_spawn_manager.ItemsSections.Unsorted, number_imgui);
						}

						ImGui::EndTabItem();
					}

					ImGui::EndTabBar();
				}
				

				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Weapons"))
			{
				if (ImGui::Checkbox("Spawn with addons equipped", &imgui_spawn_manager.SpawnEquipped) && imgui_spawn_manager.SpawnEquipped)
				{
					imgui_spawn_manager.SpawnWithLooseAddons = false;
				}
				ImGui::SetItemTooltip("Installs the first compatible addon of each type. If the launcher and silencer conflict, installs the launcher.");

				if (ImGui::Checkbox("Spawn with loose addons in inventory", &imgui_spawn_manager.SpawnWithLooseAddons) && imgui_spawn_manager.SpawnWithLooseAddons)
				{
					imgui_spawn_manager.SpawnEquipped = false;
				}
				ImGui::SetItemTooltip("Spawns the weapon and one of each compatible addon as separate items in the inventory.");

				auto translate_difficulty = [](ESingleGameDifficulty value) -> const char* {
					switch (value)
					{
					case egdNovice:
					{
						return "novice";
					}
					case egdStalker:
					{
						return "stalker";
					}
					case egdVeteran:
					{
						return "veteran";
					}
					case egdMaster:
					{
						return "master";
					}
					default:
						return "unknown";
					}
					};

				ImGui::Columns(2, "##filter_columns", true);

				// Left column - FILTERING (modifies data subset)
				ImGui::TextColored(ImVec4(0.8f, 0.9f, 1.0f, 1.0f), "Active Filters");
				ImGui::Separator();
				if (ImGui::Checkbox("with grenade launcher##CheckBox_InGameSpawnManager", &imgui_spawn_manager.sort_by_grenade_launcher))
				{
				}
				ImGui::SetItemTooltip("Show only weapons with underbarrel grenade launcher capability");

				if (ImGui::Checkbox("with scope##CheckBox_InGameSpawnManager", &imgui_spawn_manager.sort_by_scope_status))
				{
				}
				ImGui::SetItemTooltip("Show only weapons that support optical scopes");

				if (ImGui::Checkbox("with silencer##CheckBox_InGameSpawnManager", &imgui_spawn_manager.sort_by_silencer_status))
				{
				}
				ImGui::SetItemTooltip("Show only weapons that support suppressors");

				ImGui::NextColumn();

				// Right column - SORTING (orders existing subset)
				ImGui::TextColored(ImVec4(0.8f, 0.9f, 1.0f, 1.0f), "Sorting Methods");
				ImGui::Separator();

				if (ImGui::Checkbox("sort by max fire distance##CheckBox_InGameSpawnManager", &imgui_spawn_manager.weapon_sort_by_max_fire_distance))
				{
					imgui_spawn_manager.weapon_sort_by_max_hit_power = false;
					imgui_spawn_manager.weapon_sort_by_min_fire_distance = false;
					imgui_spawn_manager.weapon_sort_by_min_hit_power = false;
				}
				ImGui::SetItemTooltip("Sorts items by maximum fire distance field that defined in weapon section in ltx file");

				if (ImGui::Checkbox("sort by max hit power##CheckBox_InGameSpawnManager", &imgui_spawn_manager.weapon_sort_by_max_hit_power))
				{
					imgui_spawn_manager.weapon_sort_by_max_fire_distance = false;
					imgui_spawn_manager.weapon_sort_by_min_fire_distance = false;
					imgui_spawn_manager.weapon_sort_by_min_hit_power = false;
				}
				ImGui::SetItemTooltip("Sorts items by maximum hit_power field for current game difficulty[%s] that defined in weapon section in ltx file", translate_difficulty(g_SingleGameDifficulty));

				if (ImGui::Checkbox("sort by min fire distance##CheckBox_InGameSpawnManager", &imgui_spawn_manager.weapon_sort_by_min_fire_distance))
				{
					imgui_spawn_manager.weapon_sort_by_max_hit_power = false;
					imgui_spawn_manager.weapon_sort_by_max_fire_distance = false;
					imgui_spawn_manager.weapon_sort_by_min_hit_power = false;
				}
				ImGui::SetItemTooltip("Sorts items by minimal fire_distance field that defined in weapon section in ltx file");

				if (ImGui::Checkbox("sort by min hit power##CheckBox_InGameSpawnManager", &imgui_spawn_manager.weapon_sort_by_min_hit_power))
				{
					imgui_spawn_manager.weapon_sort_by_max_hit_power = false;
					imgui_spawn_manager.weapon_sort_by_max_fire_distance = false;
					imgui_spawn_manager.weapon_sort_by_min_fire_distance = false;
				}
				ImGui::SetItemTooltip("Sorts items by minimal hit_power field for current game difficulty[%s]that defined in weapon section in ltx file", translate_difficulty(g_SingleGameDifficulty));
				
				ImGui::Columns(1);

				ImGui::Text("current difficulty: %s", translate_difficulty(g_SingleGameDifficulty));
				SectionStatistics(imgui_spawn_manager.WeaponsSections);
				RenderBulkSpawn(imgui_spawn_manager.WeaponsSections);

				static string128 weaponSearchBuffer = "";
				ImGui::InputText("Search##Weapons", weaponSearchBuffer, IM_ARRAYSIZE(weaponSearchBuffer));

				Section filteredWeapons = FilterSectionsWithSearch(imgui_spawn_manager.WeaponsSections.Sorted, weaponSearchBuffer);

				if (imgui_spawn_manager.sort_by_max_cost)
				{
					maxSortCost(imgui_spawn_manager.WeaponsSections.Sorted);
				}
				else if (imgui_spawn_manager.sort_by_min_cost)
				{
					minSortCost(imgui_spawn_manager.WeaponsSections.Sorted);
				}

				if (imgui_spawn_manager.weapon_sort_by_max_fire_distance)
				{
					std::sort(imgui_spawn_manager.WeaponsSections.Sorted.begin(), imgui_spawn_manager.WeaponsSections.Sorted.end(),
						[](const auto& pair_left, const auto& pair_right) -> bool
						{
							if (pair_left.second && pair_right.second)
							{
								const char* pLeftName = pair_left.first.data();
								const char* pRightName = pair_right.first.data();

								float value_left{};
								float value_right{};

								if (pSettings->line_exist(pLeftName, "fire_distance"))
								{
									value_left = pSettings->r_float(pLeftName, "fire_distance");
								}

								if (pSettings->line_exist(pRightName, "fire_distance"))
								{
									value_right = pSettings->r_float(pRightName, "fire_distance");
								}

								return value_left > value_right;
							}

							return false;
						});
				}

				if (imgui_spawn_manager.weapon_sort_by_min_fire_distance)
				{
					std::sort(imgui_spawn_manager.WeaponsSections.Sorted.begin(), imgui_spawn_manager.WeaponsSections.Sorted.end(),
						[](const auto& pair_left, const auto& pair_right) -> bool
						{
							if (pair_left.second && pair_right.second)
							{
								const char* pLeftName = pair_left.first.data();
								const char* pRightName = pair_right.first.data();

								float value_left{};
								float value_right{};

								if (pSettings->line_exist(pLeftName, "fire_distance"))
								{
									value_left = pSettings->r_float(pLeftName, "fire_distance");
								}

								if (pSettings->line_exist(pRightName, "fire_distance"))
								{
									value_right = pSettings->r_float(pRightName, "fire_distance");
								}

								return value_left < value_right;
							}

							return false;
						});
				}

				if (imgui_spawn_manager.weapon_sort_by_max_hit_power)
				{
					std::sort(imgui_spawn_manager.WeaponsSections.Sorted.begin(), imgui_spawn_manager.WeaponsSections.Sorted.end(), [](const auto& pair_left, const auto& pair_right)->bool {
						if (pair_left.second && pair_right.second)
						{
							float value_left{};
							const char* pLeftName = pair_left.first.data();
							if (pSettings->line_exist(pLeftName, "hit_power"))
							{
								auto hit_str = pSettings->r_string_wb(pLeftName, "hit_power");
								value_left = SpawnManager_ParseHitPower(hit_str);
							}

							float value_right{};
							const char* pRightName = pair_right.first.data();
							if (pSettings->line_exist(pRightName, "hit_power"))
							{
								auto hit_str = pSettings->r_string_wb(pRightName, "hit_power");
								value_right = SpawnManager_ParseHitPower(hit_str);
							}

							return value_left > value_right;
						}

						return false;
						});
				}

				if (imgui_spawn_manager.weapon_sort_by_min_hit_power)
				{
					std::sort(imgui_spawn_manager.WeaponsSections.Sorted.begin(), imgui_spawn_manager.WeaponsSections.Sorted.end(),
						[](const auto& pair_left, const auto& pair_right) -> bool
						{
							if (pair_left.second && pair_right.second)
							{
								float value_left{};
								const char* pLeftName = pair_left.first.data();
								if (pSettings->line_exist(pLeftName, "hit_power"))
								{
									auto hit_str = pSettings->r_string_wb(pLeftName, "hit_power");
									value_left = SpawnManager_ParseHitPower(hit_str);
								}

								float value_right{};
								const char* pRightName = pair_right.first.data();
								if (pSettings->line_exist(pRightName, "hit_power"))
								{
									auto hit_str = pSettings->r_string_wb(pRightName, "hit_power");
									value_right = SpawnManager_ParseHitPower(hit_str);
								}

								return value_left < value_right;
							}

							return false;
						});
				}

				if (imgui_spawn_manager.sort_by_grenade_launcher ||
					imgui_spawn_manager.sort_by_scope_status ||
					imgui_spawn_manager.sort_by_silencer_status)
				{
					Section tempFiltered;

					std::copy_if(
						filteredWeapons.begin(),
						filteredWeapons.end(),
						std::back_inserter(tempFiltered),
						[&](const auto& pair) {
							if (!pair.second)
								return false;

							const char* section = pair.first.data();
							bool meetsConditions = true;

							if (imgui_spawn_manager.sort_by_grenade_launcher)
							{
								if (!pSettings->line_exist(section, "grenade_launcher_status"))
									meetsConditions = false;
								else if (pSettings->r_u32(section, "grenade_launcher_status") <= 0)
									meetsConditions = false;
							}

							if (meetsConditions && imgui_spawn_manager.sort_by_scope_status)
							{
								if (!pSettings->line_exist(section, "scope_status"))
									meetsConditions = false;
								else if (pSettings->r_u32(section, "scope_status") <= 0)
									meetsConditions = false;
							}

							if (meetsConditions && imgui_spawn_manager.sort_by_silencer_status)
							{
								if (!pSettings->line_exist(section, "silencer_status"))
									meetsConditions = false;
								else if (pSettings->r_u32(section, "silencer_status") <= 0)
									meetsConditions = false;
							}

							return meetsConditions;
						}
					);

					filteredWeapons = std::move(tempFiltered);
				}

				size_t number_imgui{};
				SpawnManager_ProcessSections(filteredWeapons, number_imgui);

				if (imgui_spawn_manager.WeaponsSections.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.WeaponsSections.Unsorted, number_imgui);
				}

				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Ammo"))
			{
				size_t number_imgui{};
				SectionStatistics(imgui_spawn_manager.AmmoSections);
				RenderBulkSpawn(imgui_spawn_manager.AmmoSections);

				static string128 searchBuffer = "";
				ImGui::InputText("Search##Ammo", searchBuffer, IM_ARRAYSIZE(searchBuffer));

				Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.AmmoSections.Sorted, searchBuffer);
				SpawnManager_ProcessSections(filteredList, number_imgui);

				if (imgui_spawn_manager.sort_by_max_cost)
				{
					maxSortCost(imgui_spawn_manager.AmmoSections.Sorted);
				}
				else if (imgui_spawn_manager.sort_by_min_cost)
				{
					minSortCost(imgui_spawn_manager.AmmoSections.Sorted);
				}

				if (imgui_spawn_manager.AmmoSections.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.AmmoSections.Unsorted, number_imgui);
				}

				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Addons"))
			{
				size_t number_imgui{};
				SectionStatistics(imgui_spawn_manager.AddonSections);
				RenderBulkSpawn(imgui_spawn_manager.AddonSections);
				static string128 searchBuffer = "";
				ImGui::InputText("Search##Addons", searchBuffer, IM_ARRAYSIZE(searchBuffer));

				Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.AddonSections.Sorted, searchBuffer);
				SpawnManager_ProcessSections(filteredList, number_imgui);

				if (imgui_spawn_manager.sort_by_max_cost)
				{
					maxSortCost(imgui_spawn_manager.AddonSections.Sorted);
				}
				else if (imgui_spawn_manager.sort_by_min_cost)
				{
					minSortCost(imgui_spawn_manager.AddonSections.Sorted);
				}
				if (imgui_spawn_manager.AddonSections.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.AddonSections.Unsorted, number_imgui);
				}

				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Artefacts"))
			{
				size_t number_imgui{};
				SectionStatistics(imgui_spawn_manager.ArtefactSections);
				RenderBulkSpawn(imgui_spawn_manager.ArtefactSections);

				static string128 searchBuffer = "";
				ImGui::InputText("Search##Artefacts", searchBuffer, IM_ARRAYSIZE(searchBuffer));

				Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.ArtefactSections.Sorted, searchBuffer);
				SpawnManager_ProcessSections(filteredList, number_imgui);

				if (imgui_spawn_manager.sort_by_max_cost)
				{
					maxSortCost(imgui_spawn_manager.ArtefactSections.Sorted);
				}
				else if (imgui_spawn_manager.sort_by_min_cost)
				{
					minSortCost(imgui_spawn_manager.ArtefactSections.Sorted);
				}
				if (imgui_spawn_manager.ArtefactSections.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.ArtefactSections.Unsorted, number_imgui);
				}

				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Outfits"))
			{
				RenderOutfitSections();
				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Multiplayer Stuff"))
			{
				size_t number_imgui{};
				SectionStatistics(imgui_spawn_manager.MpStuffSections);
				static string128 searchBuffer = "";
				ImGui::InputText("Search##Multiplayer", searchBuffer, IM_ARRAYSIZE(searchBuffer));

				Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.MpStuffSections.Sorted, searchBuffer);
				SpawnManager_ProcessSections(filteredList, number_imgui);

				if (imgui_spawn_manager.sort_by_max_cost)
				{
					maxSortCost(imgui_spawn_manager.MpStuffSections.Sorted);
				}
				else if (imgui_spawn_manager.sort_by_min_cost)
				{
					minSortCost(imgui_spawn_manager.MpStuffSections.Sorted);
				}
				if (imgui_spawn_manager.MpStuffSections.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.MpStuffSections.Unsorted, number_imgui);
				}

				ImGui::EndTabItem();
			}

			if (imgui_spawn_manager.NpcList.size() > 0)
			{
				if (ImGui::BeginTabItem("NPC"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.NpcList.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##NpcList", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.NpcList, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (imgui_spawn_manager.Monsters.size() > 0)
			{
				if (ImGui::BeginTabItem("Monsters"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.Monsters.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##Monsters", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Monsters, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (ImGui::BeginTabItem("Squads"))
			{
				size_t number_imgui{};
				imgui_spawn_manager.SpawnAsSquad = true;
				if (EngineExternal().ShadowOfChernobylMode())
				{
					ImGui::TextWrapped("Shadow of Chernobyl has no squads: count is the group size (empty = %d). Smart terrains pick the group up.", SquadSpawn::SocDefaultGroupSize);
				}
				else if (EngineExternal().ClearSkyMode())
				{
					ImGui::TextWrapped("Squads from misc\\squad_descr.ltx spawn in the nearest free smart or smart of their faction.");
				}
				SectionStatistics(imgui_spawn_manager.Squads);
				static string128 searchBuffer = "";
				ImGui::InputText("Search##Squads", searchBuffer, IM_ARRAYSIZE(searchBuffer));

				Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Squads.Sorted, searchBuffer);
				SpawnManager_ProcessSections(filteredList, number_imgui);

				if (imgui_spawn_manager.Squads.Unsorted.size() > 0)
				{
					ImGui::SeparatorText("Unsorted");
					SpawnManager_ProcessSections(imgui_spawn_manager.Squads.Unsorted, number_imgui);
				}

				imgui_spawn_manager.SpawnAsSquad = false;
				ImGui::EndTabItem();
			}

			if (imgui_spawn_manager.Anomalies.size() > 0)
			{
				if (ImGui::BeginTabItem("Anomalies"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.Anomalies.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##Anomalies", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Anomalies, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (imgui_spawn_manager.Vehicles.size() > 0)
			{
				if (ImGui::BeginTabItem("Vehicles"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.Vehicles.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##Vehicles", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Vehicles, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (imgui_spawn_manager.Explosives.size() > 0)
			{
				if (ImGui::BeginTabItem("Explosives"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.Explosives.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##Explosives", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Explosives, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (imgui_spawn_manager.DynamicObjects.size() > 0)
			{
				if (ImGui::BeginTabItem("Dynamic Objects"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.DynamicObjects.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##DynamicObjects", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.DynamicObjects, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			if (imgui_spawn_manager.Others.size() > 0)
			{
				if (ImGui::BeginTabItem("Others"))
				{
					size_t number_imgui{};
					ImGui::Text("total sections count: %zu", imgui_spawn_manager.Others.size());
					static string128 searchBuffer = "";
					ImGui::InputText("Search##Others", searchBuffer, IM_ARRAYSIZE(searchBuffer));

					Section filteredList = FilterSectionsWithSearch(imgui_spawn_manager.Others, searchBuffer);
					SpawnManager_ProcessSections(filteredList, number_imgui);

					ImGui::EndTabItem();
				}
			}

			ImGui::EndTabBar();
		}
	}
	ImGui::End();
	ImGui::PopStyleColor(1);
}

static float ReadOutfitBoneArmor(const char* Name)
{
	const char* Protection = READ_IF_EXISTS(pSettings, r_string, Name, "bones_koeff_protection", nullptr);
	if (!Protection || !pSettings->section_exist(Protection))
	{
		return 0.0f;
	}

	const int Slot = READ_IF_EXISTS(pSettings, r_s32, Name, "slot", -1);
	const char* Bone = Slot == HELMET_SLOT - 1 ? "bip01_head" : "bip01_spine";
	const char* ArmorParams = READ_IF_EXISTS(pSettings, r_string, Protection, Bone, nullptr);
	if (!ArmorParams)
	{
		ArmorParams = READ_IF_EXISTS(pSettings, r_string, Protection, "default", nullptr);
	}

	string64 Armor;
	return ArmorParams ? static_cast<float>(atof(_GetItem(ArmorParams, 1, Armor))) : 0.0f;
}

static void RenderOutfitSections()
{
	const SectionData& Outfits = imgui_spawn_manager.OutfitSections;
	SectionStatistics(Outfits);
	RenderBulkSpawn(Outfits);

	static string128 Search = "";
	ImGui::InputText("Search##Outfits", Search, IM_ARRAYSIZE(Search));

	enum OutfitSlotFilter
	{
		AllSlots,
		OutfitSlot,
		HelmetSlot,
		OtherSlots,
	};

	static int SlotFilter = AllSlots;
	constexpr const char* SlotLabels[] = {"All", "Outfit", "Helmet", "Other"};
	ImGui::Combo("Equipment slot", &SlotFilter, SlotLabels, IM_ARRAYSIZE(SlotLabels));

	struct OutfitSortOption
	{
		const char* Label;
		const char* Key;
		float Default = 0.0f;
	};

	static constexpr char BoneArmorKey[] = "bones_koeff_protection";
	constexpr OutfitSortOption SortOptions[] = {
		{"Default", nullptr},
		{"Equipment slot", "slot", -1.0f},
		{"Burn protection", "burn_protection"},
		{"Shock protection", "shock_protection"},
		{"Chemical burn protection", "chemical_burn_protection"},
		{"Radiation protection", "radiation_protection"},
		{"Psi protection", "telepatic_protection"},
		{"Wound protection", "wound_protection"},
		{"Ballistic armor (body/head)", BoneArmorKey},
		{"Fire wound coefficient", "fire_wound_protection"},
		{"Strike protection", "strike_protection"},
		{"Explosion protection", "explosion_protection"},
		{"Artefact slots", "artefact_count"},
		{"Carry weight bonus", "additional_inventory_weight2"},
		{"Weight", "inv_weight"},
		{"Cost", "cost"},
	};

	static int SortIndex = 0;
	static bool Descending = true;
	if (ImGui::BeginCombo("Sort by", SortOptions[SortIndex].Label))
	{
		for (int Index = 0; Index < IM_ARRAYSIZE(SortOptions); ++Index)
		{
			if (ImGui::Selectable(SortOptions[Index].Label, Index == SortIndex))
			{
				SortIndex = Index;
			}
		}
		ImGui::EndCombo();
	}

	ImGui::SetItemTooltip("Sorts by base configuration values.");

	const char* SortKey = SortOptions[SortIndex].Key;
	bool SortDescending = Descending;
	if (SortKey)
	{
		ImGui::SameLine();
		ImGui::Checkbox("Descending", &Descending);
		SortDescending = Descending;
	}
	else if (imgui_spawn_manager.sort_by_max_cost || imgui_spawn_manager.sort_by_min_cost)
	{
		SortKey = "cost";
		SortDescending = imgui_spawn_manager.sort_by_max_cost;
	}

	auto PrepareList = [&](const Section& Source)
	{
		Section Result = FilterSectionsWithSearch(Source, Search);
		if (SlotFilter != AllSlots)
		{
			std::erase_if(Result, [&](const auto& Entry)
			{
				const int Slot = READ_IF_EXISTS(pSettings, r_s32, Entry.first.data(), "slot", -1);
				const OutfitSlotFilter Category = Slot == OUTFIT_SLOT - 1 ? OutfitSlot : Slot == HELMET_SLOT - 1 ? HelmetSlot : OtherSlots;
				return SlotFilter != Category;
			});
		}

		if (SortKey)
		{
			const float Default = SortOptions[SortIndex].Default;
			auto GetValue = [&](const char* Name)
			{
				const float Value = SortKey == BoneArmorKey ? ReadOutfitBoneArmor(Name) : READ_IF_EXISTS(pSettings, r_float, Name, SortKey, Default);
				return std::isfinite(Value) ? Value : Default;
			};
			std::sort(Result.begin(), Result.end(), [&](const auto& Left, const auto& Right)
			{
				const float LeftValue = GetValue(Left.first.data());
				const float RightValue = GetValue(Right.first.data());
				if (LeftValue != RightValue)
				{
					return SortDescending ? LeftValue > RightValue : LeftValue < RightValue;
				}
				return Left.first < Right.first;
			});
		}
		return Result;
	};

	size_t WidgetIndex = 0;
	const Section Sorted = PrepareList(Outfits.Sorted);
	SpawnManager_ProcessSections(Sorted, WidgetIndex);

	const Section Unsorted = PrepareList(Outfits.Unsorted);
	if (!Unsorted.empty())
	{
		ImGui::SeparatorText("Unsorted");
		SpawnManager_ProcessSections(Unsorted, WidgetIndex);
	}
}

void SpawnManager_ProcessSections(const Section& sections, size_t& number_imgui)
{
	auto sm_process_button = [](bool is_table, const xr_string_view& section_name, CInifile::Sect* pSection, size_t& number_imgui) {
		string128 imname{};
		memcpy(imname, section_name.data(), section_name.size());
		imname[section_name.size()] = '\0';

		string16 index{};
		xr_sprintf(index, sizeof(index), "##%zu", number_imgui);
		memcpy(imname + section_name.size(), index, sizeof(index));

		const auto& Highlighted = imgui_spawn_manager.HighlightedSections;
		const bool IsCompatible = std::find(Highlighted.begin(), Highlighted.end(), pSection->Name) != Highlighted.end();
		if (IsCompatible)
		{
			ImGui::PushStyleColor(ImGuiCol_Button, ImVec4(0.10f, 0.41f, 0.47f, 0.90f));
			ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0.17f, 0.55f, 0.62f, 0.95f));
			ImGui::PushStyleColor(ImGuiCol_ButtonActive, ImVec4(0.20f, 0.66f, 0.73f, 1.0f));
		}

		const bool IsPressed = SpawnManager_RenderButtonOrImage(pSection, imname);
		if (IsCompatible)
		{
			ImGui::PopStyleColor(3);
			if (ImGui::IsItemVisible())
			{
				const ImU32 Border = ImGui::GetColorU32(ImVec4(0.36f, 0.89f, 0.96f, 1.0f));
				ImGui::GetWindowDrawList()->AddRect(ImGui::GetItemRectMin(), ImGui::GetItemRectMax(), Border, ImGui::GetStyle().FrameRounding, 0, 2.0f);
			}
		}

		if (IsPressed)
		{
			SpawnManager_HandleButtonPress(pSection);
		}

		SpawnManager_RenderTooltip(pSection);

		if (!is_table)
			ImGui::NewLine();

		++number_imgui;
		};

	if (imgui_spawn_manager.render_as_table)
	{
		ImGuiTableFlags flags =
			ImGuiTableFlags_Borders |
			ImGuiTableFlags_SizingStretchSame;

		constexpr size_t kSpawnManagerTableViewColumnSize = 5;
		size_t size_of_sections = sections.size();
		size_t row_max = (size_of_sections + kSpawnManagerTableViewColumnSize - 1) / kSpawnManagerTableViewColumnSize;

		if (ImGui::BeginTable("##SpawnManagerRenderAsTable", kSpawnManagerTableViewColumnSize, flags))
		{
			for (size_t row = 0; row < row_max; ++row)
			{
				ImGui::TableNextRow();

				for (size_t column = 0; column < kSpawnManagerTableViewColumnSize; ++column)
				{
					size_t current_section_index = row * kSpawnManagerTableViewColumnSize + column;

					if (current_section_index < size_of_sections)
					{
						ImGui::TableSetColumnIndex((int)column);

						const auto& pair = sections[current_section_index];

						const xr_string_view& section_name = pair.first;
						CInifile::Sect* pSection = pair.second;

						if (!section_name.empty() && pSection)
						{
							sm_process_button(imgui_spawn_manager.render_as_table, section_name, pSection, number_imgui);
						}
					}
				}
			}
			ImGui::EndTable();
		}
	}
	else
	{
		for (const auto& data : sections)
		{
			const auto& section_name = data.first;
			const auto& pSection = data.second;

			if (!section_name.empty() && pSection)
			{
				sm_process_button(imgui_spawn_manager.render_as_table, section_name, pSection, number_imgui);
			}
		}
	}
}

namespace SpawnManagerMarks
{
	bool HasInstalledUpgrades(const char* SectionName)
	{
		if (!pSettings->line_exist(SectionName, "upgrades") || !pSettings->line_exist(SectionName, "installed_upgrades"))
		{
			return false;
		}

		const char* Upgrades = pSettings->r_string(SectionName, "installed_upgrades");
		return Upgrades && _GetItemCount(Upgrades) > 0;
	}

	void DrawTexture(const char* TextureName, const ImVec2& Min, const ImVec2& Size, u32 Color)
	{
		if (!TextureName || !TextureName[0])
		{
			return;
		}

		IUIShader::TextureSurface Surface;
		Frect Rect;
		const char* Extension = strext(TextureName);
		if (Extension && !_stricmp(Extension, ".svg"))
		{
			xr_string Path = "ui" PLATFORM_SLASH_STR;
			Path += TextureName;
			if (!FS.exist(_game_textures_, Path.c_str()))
			{
				return;
			}

			SVGTintRGBA Tint;
			if (Color)
			{
				Tint.SetFromColourDword(Color);
			}

			const auto& Shader = UI().GetVectorShader(TextureName, Size.x, Size.y, Tint);
			if (!Shader)
			{
				return;
			}

			Surface = Shader->GetTextureSurface();
			Rect = UI().GetVectorUV(TextureName, Size.x, Size.y, Tint);
			Color = 0;
		}
		else
		{
			const TEX_INFO Info = CUITextureMaster::FindItem(TextureName);
			const char* FileName = Info.get_file_name();
			if (!FileName || !FileName[0])
			{
				return;
			}

			const auto Bitmap = ::Render->getSurface(FileName);
			Surface = {Bitmap.Surface, Bitmap.w, Bitmap.h};
			Rect = Info.get_rect();
		}

		if (!Surface.Handle || Surface.Width <= 0.0f || Surface.Height <= 0.0f || Rect.width() <= 0.0f || Rect.height() <= 0.0f)
		{
			return;
		}

		const ImU32 Tint = Color ? IM_COL32(color_get_R(Color), color_get_G(Color), color_get_B(Color), color_get_A(Color)) : IM_COL32_WHITE;
		ImGui::GetWindowDrawList()->AddImage(Surface.Handle, Min, ImVec2(Min.x + Size.x, Min.y + Size.y),
			ImVec2(Rect.x1 / Surface.Width, Rect.y1 / Surface.Height), ImVec2(Rect.x2 / Surface.Width, Rect.y2 / Surface.Height), Tint);
	}

	// Draws the inventory cell marks over the last item button.
	void DrawItemMarks(const char* SectionName)
	{
		const ImVec2 Min = ImGui::GetItemRectMin();
		const ImVec2 Max = ImGui::GetItemRectMax();
		const ImVec2 Padding = ImGui::GetStyle().FramePadding;
		constexpr float MarkSize = 16.0f;

		if (HasInstalledUpgrades(SectionName))
		{
			DrawTexture("ui_upgrade_arrow2", ImVec2(Min.x + Padding.x, Min.y + Padding.y), ImVec2(MarkSize, MarkSize), color_rgba(255, 255, 255, 180));
		}

		const char* AmmoClassSection = HudAmmoClass::FindClassSection(SectionName);
		const auto MarkEnabled = HudAmmoClass::FindLine(SectionName, nullptr, "item_custom_mark", "");
		const bool HasMark = MarkEnabled ? pSettings->r_bool(MarkEnabled.Section, MarkEnabled.Key) : HudAmmoClass::HasClassMark(AmmoClassSection);
		if (HasMark)
		{
			const auto TextureLine = HudAmmoClass::FindLine(SectionName, AmmoClassSection, "item_custom_mark_texture", "mark_texture");
			const auto SizeLine = HudAmmoClass::FindLine(SectionName, AmmoClassSection, "item_custom_mark_size", "mark_size");
			const auto ColorLine = HudAmmoClass::FindLine(SectionName, AmmoClassSection, "item_custom_mark_clr", "mark_clr");
			const auto AnchorLine = HudAmmoClass::FindLine(SectionName, AmmoClassSection, "item_custom_mark_anchor", "mark_anchor");
			const auto OffsetLine = HudAmmoClass::FindLine(SectionName, AmmoClassSection, "item_custom_mark_offset", "mark_offset");

			const char* Texture = TextureLine ? pSettings->r_string(TextureLine.Section, TextureLine.Key) : nullptr;
			Fvector2 Size = SizeLine ? pSettings->r_fvector2(SizeLine.Section, SizeLine.Key) : Fvector2().set(MarkSize, MarkSize);
			if (Size.x <= 0.0f || Size.y <= 0.0f)
			{
				Size.set(MarkSize, MarkSize);
			}
			const u32 Color = ColorLine ? pSettings->r_color(ColorLine.Section, ColorLine.Key) : 0;
			const auto Anchor = CInventoryItem::ParseInvCellAnchor(AnchorLine ? pSettings->r_string(AnchorLine.Section, AnchorLine.Key) : nullptr);
			const Fvector2 Inset = OffsetLine ? pSettings->r_fvector2(OffsetLine.Section, OffsetLine.Key) : Fvector2().set(0.0f, 0.0f);
			const Fvector2 ContentSize = Fvector2().set(Max.x - Min.x - 2.0f * Padding.x, Max.y - Min.y - 2.0f * Padding.y);
			const Fvector2 Position = InventoryUtilities::CalcInvCellAnchorPos(ContentSize, Size, Anchor, Inset);
			DrawTexture(Texture, ImVec2(Min.x + Padding.x + Position.x, Min.y + Padding.y + Position.y), ImVec2(Size.x, Size.y), Color);
		}

		if (READ_IF_EXISTS(pSettings, r_bool, SectionName, "quest_item", false))
		{
			const ImVec2 Position(Max.x - Padding.x - MarkSize, Min.y + Padding.y);
			DrawTexture(InventoryUtilities::QuestMarkTexture, Position, ImVec2(MarkSize, MarkSize), InventoryUtilities::QuestMarkColor);
		}
	}
}

bool SpawnManager_RenderButtonOrImage(CInifile::Sect* section, const char* imname)
{
	auto name = section->Name.c_str();

	bool isIcon = section->line_exist("inv_grid_x")
		&& section->line_exist("inv_grid_y")
		&& section->line_exist("inv_grid_width")
		&& section->line_exist("inv_grid_height");

	bool HasLabel = false;
	if (imgui_spawn_manager.Use3DIcons && isIcon)
	{
		const float Scale = READ_IF_EXISTS(pSettings, r_float, name, "inv_scale", 1.0f);
		const float Divisor = Scale > 1.0f ? 2.0f : 1.0f;
		const ImVec2 Size(pSettings->r_float(name, "inv_grid_width") * INV_GRID_WIDTH(Scale) / Divisor, pSettings->r_float(name, "inv_grid_height") * INV_GRID_HEIGHT(Scale) / Divisor);
		if (Size.x > 0.0f && Size.y > 0.0f)
		{
			ImGui::SeparatorText(name);
			HasLabel = true;
			const ImVec2 Padding = ImGui::GetStyle().FramePadding;
			const ImVec2 ButtonSize(Size.x + Padding.x * 2.0f, Size.y + Padding.y * 2.0f);
			const bool IsVisible = ImGui::IsRectVisible(ButtonSize);
			auto* Icon = IsVisible ? imgui_spawn_manager.IconCache.Get(name) : nullptr;
			if (Icon || !IsVisible)
			{
				ImGui::PushID(imname);
				const bool IsPressed = ImGui::Button("##3d_icon", ButtonSize);
				ImGui::PopID();
				if (Icon && ImGui::IsItemVisible())
				{
					const ImVec2 Min = ImGui::GetItemRectMin();
					SpawnManagerIconDrawData Data{Icon, ImVec2(Min.x + Padding.x, Min.y + Padding.y), Size};
					auto* DrawList = ImGui::GetWindowDrawList();
					DrawList->AddCallback(SpawnManagerDrawIcon, &Data, sizeof(Data));
					DrawList->AddCallback(ImDrawCallback_ResetRenderState, nullptr);
				}
				if (ImGui::IsItemVisible())
				{
					SpawnManagerMarks::DrawItemMarks(name);
				}
				return IsPressed;
			}
		}
	}
	const auto surface = READ_IF_EXISTS(pSettings, r_string, name, "icons_texture", "ui\\ui_icon_equipment");
	const auto surfaceParams = ::Render->getSurface(surface);

	if (surfaceParams.Surface == nullptr || !isIcon)
		return ImGui::Button(imname);

	float scaleIcon = READ_IF_EXISTS(pSettings, r_float, name, "inv_scale", 1.0f);
	float x = pSettings->r_float(name, "inv_grid_x") * INV_GRID_WIDTH(scaleIcon);
	float y = pSettings->r_float(name, "inv_grid_y") * INV_GRID_HEIGHT(scaleIcon);
	float w = pSettings->r_float(name, "inv_grid_width") * INV_GRID_WIDTH(scaleIcon);
	float h = pSettings->r_float(name, "inv_grid_height") * INV_GRID_HEIGHT(scaleIcon);

	if (!HasLabel)
	{
		ImGui::SeparatorText(name);
	}
	bool isScaleIcon = scaleIcon > 1.0f;

	const bool IsPressed = ImGui::ImageButton(imname, surfaceParams.Surface, { w / (1 + isScaleIcon), h / (1 + isScaleIcon)},
		{ x / surfaceParams.w, y / surfaceParams.h },
		{ (x + w) / surfaceParams.w, (y + h) / surfaceParams.h });
	if (ImGui::IsItemVisible())
	{
		SpawnManagerMarks::DrawItemMarks(name);
	}
	return IsPressed;
}

static bool SpawnOnLevel()
{
	const bool Invert = pInput && pInput->iGetAsyncKeyState(SDL_SCANCODE_LCTRL);
	return imgui_spawn_manager.spawn_on_level != Invert;
}

static void QueueSpawnCommand(const char* SectionName, bool OnLevel, bool IsSquad, int Count)
{
	xr_string Command = IsSquad ? "g_spawn_squad " : OnLevel ? "g_spawn " : "g_spawn_inv ";
	Command += SectionName;
	if (Count > 0)
	{
		Command += " ";
		Command += xr_string::ToString(Count);
	}

	execute_console_command_deferred(Console, Command.c_str());
}

struct SpawnManagerWeaponAddons
{
	WeaponSpawnAddons Equipped;
	xr_vector<shared_str> Loose;
};

static SpawnManagerWeaponAddons ReadSpawnManagerWeaponAddons(const char* SectionName)
{
	using Weapon = CSE_ALifeItemWeapon;
	using WeaponBoneVisibility::ReadString;

	const auto ReadStatus = [](const char* Section, const char* Field)
	{
		return READ_IF_EXISTS(pSettings, r_u32, Section, Field, ALife::eAddonDisabled);
	};

	u32 ScopeStatus = ReadStatus(SectionName, "scope_status");
	u32 SilencerStatus = ReadStatus(SectionName, "silencer_status");
	u32 LauncherStatus = ReadStatus(SectionName, "grenade_launcher_status");
	const char* Silencer = ReadString(SectionName, "silencer_name");
	const char* Launcher = ReadString(SectionName, "grenade_launcher_name");

	xr_vector<shared_str> Scopes;
	bool AlternateScopes = false;
	const auto AppendScopes = [&](const char* List, bool IsUpgrade)
	{
		for (int Index = 0, Count = _GetItemCount(List); Index < Count; ++Index)
		{
			string128 Scope;
			_GetItem(List, Index, Scope);
			if (IsUpgrade && xr_strcmp(Scope, "none") == 0)
			{
				AlternateScopes = false;
			}
			else
			{
				Scopes.emplace_back(Scope);
			}
		}
	};
	const auto AppendLegacyScopes = [&](const char* Section)
	{
		if (pSettings->line_exist(Section, "scopes_sect"))
		{
			AppendScopes(ReadString(Section, "scopes_sect"), false);
		}
		else
		{
			Scopes.emplace_back(Section);
		}
	};

	if (ScopeStatus == ALife::eAddonAttachable)
	{
		const char* List = ReadString(SectionName, "scopes");
		AlternateScopes = *List && xr_strcmp(List, "none") != 0;
		if (AlternateScopes)
		{
			AppendScopes(List, false);
		}
		else
		{
			AppendLegacyScopes(SectionName);
		}
	}

	if (IsGameTypeSingle())
	{
		for (const auto& Upgrade : WeaponBoneVisibility::GetDefaultUpgradeSections(SectionName))
		{
			if (pSettings->line_exist(Upgrade, "scope_status"))
			{
				ScopeStatus = ReadStatus(Upgrade.c_str(), "scope_status");
				if (ScopeStatus != ALife::eAddonDisabled)
				{
					AlternateScopes = pSettings->line_exist(Upgrade, "scopes");
					if (AlternateScopes)
					{
						AppendScopes(ReadString(Upgrade.c_str(), "scopes"), true);
					}
					else if (ScopeStatus == ALife::eAddonAttachable)
					{
						AppendLegacyScopes(Upgrade.c_str());
					}
					else
					{
						Scopes.push_back(Upgrade);
					}
				}
			}

			if (pSettings->line_exist(Upgrade, "silencer_status"))
			{
				SilencerStatus = ReadStatus(Upgrade.c_str(), "silencer_status");
				Silencer = ReadString(Upgrade.c_str(), "silencer_name");
			}
			if (pSettings->line_exist(Upgrade, "grenade_launcher_status"))
			{
				LauncherStatus = ReadStatus(Upgrade.c_str(), "grenade_launcher_status");
				Launcher = ReadString(Upgrade.c_str(), "grenade_launcher_name");
			}
		}
	}

	SpawnManagerWeaponAddons Result;
	const auto Add = [&](const char* Name, u8 Flag, CLASS_ID SingleClass, CLASS_ID MultiplayerClass)
	{
		if (!Name || !*Name || !pSettings->line_exist(Name, "class"))
		{
			return false;
		}

		const auto Class = pSettings->r_clsid(Name, "class");
		if ((Class != SingleClass && Class != MultiplayerClass) || !IsSpawnableInventorySection(pSettings->r_section(Name)))
		{
			return false;
		}

		if (std::ranges::none_of(Result.Loose, [&](const shared_str& Entry) { return xr_strcmp(Entry.c_str(), Name) == 0; }))
		{
			Result.Loose.emplace_back(Name);
		}

		Result.Equipped.Flags |= Flag;
		return true;
	};

	if (ScopeStatus == ALife::eAddonAttachable)
	{
		for (size_t Index = 0; Index < Scopes.size() && Index <= std::numeric_limits<u8>::max(); ++Index)
		{
			const char* Name = AlternateScopes ? Scopes[Index].c_str() : ReadString(Scopes[Index].c_str(), "scope_name");
			const bool IsFirst = !(Result.Equipped.Flags & Weapon::eWeaponAddonScope);
			if (Add(Name, Weapon::eWeaponAddonScope, g_pClsidManager->addon_scope, g_pClsidManager->mp_addon_scope) && IsFirst)
			{
				Result.Equipped.ScopeIndex = static_cast<u8>(Index);
			}
		}
	}
	if (SilencerStatus == ALife::eAddonAttachable)
	{
		Add(Silencer, Weapon::eWeaponAddonSilencer, g_pClsidManager->addon_silen, g_pClsidManager->mp_addon_silen);
	}
	if (LauncherStatus == ALife::eAddonAttachable)
	{
		Add(Launcher, Weapon::eWeaponAddonGrenadeLauncher, g_pClsidManager->addon_glaun, g_pClsidManager->mp_addon_glaun);
	}

	constexpr u8 ConflictingAddons = Weapon::eWeaponAddonSilencer | Weapon::eWeaponAddonGrenadeLauncher;
	if ((Result.Equipped.Flags & ConflictingAddons) == ConflictingAddons
		&& READ_IF_EXISTS(pSettings, r_bool, SectionName, "restricted_gl_and_sil", false))
	{
		// Attaching a launcher after a silencer replaces the silencer.
		Result.Equipped.Flags &= ~Weapon::eWeaponAddonSilencer;
	}
	return Result;
}

extern CSE_Abstract* reprocess_spawn(CALifeSimulator* Simulator, CSE_Abstract* Object);

static void QueueWeaponWithAddons(const shared_str& Section, bool OnLevel, int Count, WeaponSpawnAddons Equipped, xr_vector<shared_str> Loose = {})
{
	const auto* SpawnLevel = g_pGameLevel;
	Device.callback(0, [Section, OnLevel, Count, Equipped, Loose = std::move(Loose), SpawnLevel]()
	{
		if (!g_pGameLevel || g_pGameLevel != SpawnLevel || !Level().Server || !Level().Server->game || !ai().get_alife())
		{
			return;
		}

		auto* Player = Level().CurrentEntity() ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (!Player || !pSettings->section_exist(Section.c_str()))
		{
			return;
		}

		const auto& Location = Player->ai_location();
		auto& Simulator = Level().Server->game->alife();
		if (OnLevel)
		{
			Fvector Position;
			Position.mad(Device.vCameraPosition, Device.vCameraDirection, HUD().GetCurrentRayQuery().range);
			for (int Index = 0; Index < Count; ++Index)
			{
				auto* Item = Simulator.spawn_item(Section.c_str(), Position, 0, Location.game_vertex_id(), u16(-1), true, Equipped);
				Item->cast_alife_object()->use_ai_locations(false);
			}
		}
		else
		{
			const auto SpawnInInventory = [&](const shared_str& Name, WeaponSpawnAddons Addons = {})
			{
				auto* Item = Simulator.spawn_item(Name.c_str(), Player->Position(), Location.level_vertex_id(), Location.game_vertex_id(), Player->ID(), false, Addons);
				return reprocess_spawn(&Simulator, Item);
			};

			for (int Index = 0; Index < Count; ++Index)
			{
				if (!SpawnInInventory(Section, Equipped))
				{
					break;
				}

				for (const auto& Addon : Loose)
				{
					if (pSettings->section_exist(Addon.c_str()))
					{
						SpawnInInventory(Addon);
					}
				}
			}
		}
	});
}

static void QueueSpawn(CInifile::Sect& Section, bool OnLevel, bool IsSquad, int Count)
{
	const char* Name = Section.Name.c_str();
	const bool UseAddonMode = (imgui_spawn_manager.SpawnEquipped || imgui_spawn_manager.SpawnWithLooseAddons)
		&& !IsSquad && IsGameTypeSingleCompatible() && Section.line_exist("class")
		&& g_pClsidManager->is_weapon(pSettings->r_clsid(Name, "class"));

	if (UseAddonMode)
	{
		auto Addons = ReadSpawnManagerWeaponAddons(Name);
		if (imgui_spawn_manager.SpawnWithLooseAddons)
		{
			OnLevel = false;
			if (!Addons.Loose.empty())
			{
				QueueWeaponWithAddons(Section.Name, OnLevel, Count, {}, std::move(Addons.Loose));
				return;
			}
		}
		else if (Addons.Equipped.Flags)
		{
			QueueWeaponWithAddons(Section.Name, OnLevel, Count, Addons.Equipped);
			return;
		}
	}

	QueueSpawnCommand(Name, OnLevel, IsSquad, Count);
}

static void ShowSpawnNotification(const char* Message)
{
	CActor* Player = Actor();
	if (!Player)
	{
		return;
	}

	if (imgui_spawn_manager.sound_tip)
	{
		imgui_spawn_manager.sound_tip->PlayAtPos(Player->lua_game_object(), Fvector().set(0.0f, 0.0f, 0.0f), 0.0f, sm_2D);
	}

	xr_string Text;
	if (imgui_spawn_manager.legacyNewsMode)
	{
		Text += "%c[255,160,160,160]";
		Text += g_pStringTable->translate("general_in_item").c_str();
		Text += "\\n%c[default]";
	}
	Text += Message;

	GAME_NEWS_DATA News;
	News.m_type = GAME_NEWS_DATA::eNews;
	News.news_caption = "general_in_item";
	News.news_text = Text.c_str();
	News.show_time = 3000;
	News.texture_name = "ui_ixray_spawn_icon";
	Player->AddGameNews(News);
}

static void RenderBulkSpawn(const SectionData& Group)
{
	const size_t SectionCount = Group.BulkSpawn.size();

	string64 Label;
	xr_sprintf(Label, sizeof(Label), "Spawn all (%zu)", SectionCount);
	ImGui::BeginDisabled(SectionCount == 0 || !Actor());
	const bool Pressed = ImGui::Button(Label);
	ImGui::EndDisabled();
	ImGui::SetItemTooltip("Spawns one item from each inventory section in this tab. Search, filters and count do not apply.");

	if (Pressed)
	{
		const bool OnLevel = SpawnOnLevel();
		for (CInifile::Sect* Entry : Group.BulkSpawn)
		{
			QueueSpawn(*Entry, OnLevel, false, 1);
		}

		string64 Message;
		xr_sprintf(Message, sizeof(Message), "Queued %zu inventory sections", SectionCount);
		ShowSpawnNotification(Message);
	}
}

void SpawnManager_HandleButtonPress(CInifile::Sect* section)
{
	const int InputCount = atoi(imgui_spawn_manager.spawn_count);
	const int Count = std::max(1, InputCount);
	const char* SectionName = section->Name.c_str();
	const bool IsInventoryItem = section->line_exist("cost") && section->line_exist("inv_weight");
	const bool IsSquad = imgui_spawn_manager.SpawnAsSquad
		|| (section->line_exist("class") && g_pClsidManager->is_squad(pSettings->r_clsid(SectionName, "class")));
	QueueSpawn(*section, SpawnOnLevel() || !IsInventoryItem, IsSquad, IsSquad && InputCount <= 0 ? 0 : Count);

	string128 Message;
	if (const char* NameKey = READ_IF_EXISTS(pSettings, r_string, SectionName, "inv_name", nullptr))
	{
		const shared_str Name = g_pStringTable->translate(NameKey);
		xr_sprintf(Message, sizeof(Message), "[%s] x [%d] (%s)", SectionName, Count, Name.c_str());
	}
	else
	{
		xr_sprintf(Message, sizeof(Message), "[%s] x [%d]", SectionName, Count);
	}
	ShowSpawnNotification(Message);
}

void SpawnManager_RenderTooltip(CInifile::Sect* section)
{
	if (ImGui::BeginItemTooltip())
	{
		if (section->line_exist("inv_name"))
		{
			const char* pTranslateSectionName = pSettings->r_string(section->Name.c_str(), "inv_name");
			if (pTranslateSectionName != nullptr)
			{
				const auto& pTranslatedString = g_pStringTable->translate(pTranslateSectionName);
				ImGui::Text("In game name: [%s]", Platform::ANSI_TO_UTF8(pTranslatedString.c_str()).c_str());
			}
		}

		if (section->line_exist("class"))
		{
			const char* pClass = pSettings->r_string(section->Name.c_str(), "class");
			ImGui::Text("class: [%s]", pClass);
		}

		if (section->line_exist("cost"))
		{
			const char* pCost = pSettings->r_string(section->Name.c_str(), "cost");
			ImGui::Text("cost: [%s]", pCost);
		}

		if (section->line_exist("inv_weight"))
		{
			const char* pInvW = pSettings->r_string(section->Name.c_str(), "inv_weight");
			ImGui::Text("inventory weight: [%s]", pInvW);
		}

		if (section->line_exist("hit_power"))
		{
			auto hit_str = pSettings->r_string_wb(section->Name.c_str(), "hit_power");
			float value = SpawnManager_ParseHitPower(hit_str);
			ImGui::Text("hit power: [%.2f]", value);
		}

		if (section->line_exist("fire_distance"))
		{
			const char* pField = pSettings->r_string(section->Name.c_str(), "fire_distance");
			ImGui::Text("fire distance: [%s]", pField);
		}

		ImGui::EndTooltip();
	}
}

float SpawnManager_ParseHitPower(const shared_str& hit_str) {

	Fvector4 fvHitPower{};
	string32 buffer{};
	fvHitPower[egdMaster] = (float)atof(_GetItem(*hit_str, 0, buffer));
	fvHitPower[egdNovice] = fvHitPower[egdStalker] = fvHitPower[egdVeteran] = fvHitPower[egdMaster];
	int num_game_diff_param = _GetItemCount(*hit_str);
	if (num_game_diff_param > 1)
	{
		fvHitPower[egdVeteran] = (float)atof(_GetItem(*hit_str, 1, buffer));
	}
	if (num_game_diff_param > 2)
	{
		fvHitPower[egdStalker] = (float)atof(_GetItem(*hit_str, 2, buffer));
	}
	if (num_game_diff_param > 3)
	{
		fvHitPower[egdNovice] = (float)atof(_GetItem(*hit_str, 3, buffer));
	}

	return fvHitPower[g_SingleGameDifficulty];
}

Section FilterSectionsWithSearch(const Section& sections, const char* searchBuffer)
{
	if (!searchBuffer || !*searchBuffer)
		return sections;

	xr_string searchStr = xr_strlwr_rus(Platform::UTF8_to_CP1251(searchBuffer));

	Section filtered;
	filtered.reserve(sections.size());

	std::copy_if(sections.begin(), sections.end(),
		std::back_inserter(filtered),
		[&](const xr_pair<xr_string_view, CInifile::Sect*>& pair)
		{
			if (!pair.second)
				return false;

			const char* sectionKey = pair.first.data();

			xr_string lowerSectionName = xr_strlwr_rus(sectionKey);

			const char* rawName = READ_IF_EXISTS(pSettings, r_string, sectionKey, "inv_name", sectionKey);
			if (!rawName || !*rawName)
				rawName = sectionKey;

			xr_string lowerTranslated = xr_strlwr_rus(g_pStringTable->translate(rawName).c_str());

			return lowerSectionName.find(searchStr) != xr_string::npos ||
				lowerTranslated.find(searchStr) != xr_string::npos;
		});

	return filtered;
}

void SpawnManager_OnPressed(int key)
{
	switch (key)
	{
	case SDL_Scancode::SDL_SCANCODE_ESCAPE:
	{
		if (Engine.External.EditorStates[u8(EditorUI::Game_SpawnManager)])
		{
			Engine.External.EditorStates[u8(EditorUI::Game_SpawnManager)] = false;
		}
		break;
	}
	}
}

void SpawnManager_OnReleased(int key)
{
}

