#include "StdAfx.h"
#include "InventorySorter.h"
#include "UIInventoryUtilities.h"
#include "../inventory_item.h"
#include "../Weapon.h"
#include "../WeaponAmmo.h"
#include "../CustomOutfit.h"
#include "../ActorHelmet.h"
#include "../Artefact.h"
#include "../CustomDetector.h"
#include "../Torch.h"
#include "../PDA.h"
#include "../CustomDevice.h"
#include "../eatable_item.h"
#include "../Scope.h"
#include "../Silencer.h"
#include "../GrenadeLauncher.h"
#include "../Grenade.h"
#include "../Inventory.h"
#include "../../xrCore/xr_ini.h"
#include <algorithm>
#include <cmath>
#include <ranges>
#include <tuple>
#include <utility>

static constexpr auto InventoryCategoryIds = std::to_array<std::pair<EInventorySortCategory, const char*>>({
	{EInventorySortCategory::All, "all"},
	{EInventorySortCategory::Weapons, "weapons"},
	{EInventorySortCategory::Ammo, "ammo"},
	{EInventorySortCategory::Armor, "armor"},
	{EInventorySortCategory::Devices, "devices"},
	{EInventorySortCategory::Consumables, "consumables"},
	{EInventorySortCategory::Artefacts, "artefacts"},
	{EInventorySortCategory::Attachments, "attachments"},
});

static constexpr auto InventoryOrderModeIds = std::to_array<const char*>({
	"general", "by_type", "by_weight", "by_condition", "by_cost", "by_importance", "by_novelty"
});

static constexpr u8 InventoryUnknownPriority = 250;

static void MakeInventorySortInfo(const char* prefix, const char* id, SInventorySortInfo& info)
{
	string256 key;
	xr_strconcat(key, prefix, id);
	info.Id = id;
	info.Name = key;
	xr_strconcat(key, prefix, id, "_hint");
	info.Hint = key;
}

static void ReadInventorySortInfo(const char* section, SInventorySortInfo& info)
{
	info.Name = READ_IF_EXISTS(pSettings, r_string, section, "name", info.Name.c_str());
	info.Hint = READ_IF_EXISTS(pSettings, r_string, section, "hint", info.Hint.c_str());
	info.ShowText = READ_IF_EXISTS(pSettings, r_bool, section, "show_text", info.ShowText);
}

static void LoadInventorySortInfo(const char* list, SInventorySortInfo& info)
{
	if (!pSettings->section_exist(list) || !pSettings->line_exist(list, info.Id.c_str()))
	{
		return;
	}

	string256 section;
	xr_strconcat(section, list, ":", info.Id.c_str());
	if (pSettings->section_exist(section))
	{
		ReadInventorySortInfo(section, info);
	}
}

static s64 QuantizeInventoryValue(float value)
{
	return std::llround(value / EPS);
}

static int CompareInventorySections(PIItem left, PIItem right)
{
	return xr_strcmp(left->object().cNameSect(), right->object().cNameSect());
}

static bool OrderInventoryByWeight(PIItem left, PIItem right, bool descending)
{
	const s64 leftWeight = QuantizeInventoryValue(left->Weight());
	const s64 rightWeight = QuantizeInventoryValue(right->Weight());
	if (leftWeight != rightWeight)
	{
		return descending ? leftWeight > rightWeight : leftWeight < rightWeight;
	}

	const int sections = CompareInventorySections(left, right);
	return sections ? sections > 0 : left->object().ID() > right->object().ID();
}

static bool OrderInventoryByCondition(PIItem left, PIItem right, bool descending)
{
	const bool leftUses = left->IsUsingCondition();
	const bool rightUses = right->IsUsingCondition();
	if (leftUses != rightUses)
	{
		return leftUses;
	}

	if (leftUses)
	{
		const s64 leftCondition = QuantizeInventoryValue(left->GetCondition());
		const s64 rightCondition = QuantizeInventoryValue(right->GetCondition());
		if (leftCondition != rightCondition)
		{
			return descending ? leftCondition > rightCondition : leftCondition < rightCondition;
		}
	}

	return InventoryUtilities::GreaterRoomInRuck(left, right);
}

static bool OrderInventoryByCost(PIItem left, PIItem right, bool descending)
{
	const u32 leftCost = left->Cost();
	const u32 rightCost = right->Cost();
	if (leftCost != rightCost)
	{
		return descending ? leftCost > rightCost : leftCost < rightCost;
	}

	const int sections = CompareInventorySections(left, right);
	return sections ? sections > 0 : left->object().ID() > right->object().ID();
}

static bool OrderInventoryByImportance(PIItem left, PIItem right)
{
	const bool leftQuest = left->IsQuestItem();
	const bool rightQuest = right->IsQuestItem();
	return leftQuest != rightQuest ? leftQuest : InventoryUtilities::GreaterRoomInRuck(left, right);
}

static bool OrderInventoryByNovelty(PIItem left, PIItem right, bool descending)
{
	if (const int sections = CompareInventorySections(left, right))
	{
		return descending ? sections > 0 : sections < 0;
	}

	const u16 leftId = left->object().ID();
	const u16 rightId = right->object().ID();
	return descending ? leftId > rightId : leftId < rightId;
}

bool* SInventoryOrderOptions::FindDirection(EInventoryOrderMode mode)
{
	switch (mode)
	{
	case EInventoryOrderMode::ByWeight:
		return &WeightDescending;
	case EInventoryOrderMode::ByCondition:
		return &ConditionDescending;
	case EInventoryOrderMode::ByCost:
		return &CostDescending;
	case EInventoryOrderMode::ByNovelty:
		return &NoveltyDescending;
	default:
		return nullptr;
	}
}

CInventorySorter::CInventorySorter()
{
	LoadSettings();
	LoadCategories();
	LoadCustomCategories();
	LoadOrderModes();
}

void CInventorySorter::LoadSettings()
{
	constexpr const char* SystemSection = "inventory_sort";
	if (pSettings->section_exist(SystemSection))
	{
		const char* system = READ_IF_EXISTS(pSettings, r_string, SystemSection, "system", "categories");
		if (system && !xr_strcmp(system, "ordering"))
		{
			System = EInventorySortSystem::Ordering;
		}
	}

	constexpr const char* OrderingSection = "inventory_sort:ordering";
	if (pSettings->section_exist(OrderingSection))
	{
		const auto readFlag = [](const char* key, bool& value)
		{
			value = READ_IF_EXISTS(pSettings, r_bool, "inventory_sort:ordering", key, value);
		};
		readFlag("weight_desc", DefaultOptions.WeightDescending);
		readFlag("condition_desc", DefaultOptions.ConditionDescending);
		readFlag("cost_desc", DefaultOptions.CostDescending);
		readFlag("novelty_desc", DefaultOptions.NoveltyDescending);
	}
}

void CInventorySorter::LoadCategories()
{
	for (const auto& [category, id] : InventoryCategoryIds)
	{
		SInventorySortCategoryInfo& info = Categories[category];
		MakeInventorySortInfo("st_inv_sort_", id, info);
		LoadInventorySortInfo("inventory_sort_categories", info);
	}
}

void CInventorySorter::LoadCustomCategories()
{
	constexpr const char* List = "inventory_sort_custom";
	if (!pSettings->section_exist(List))
	{
		return;
	}

	constexpr u32 MaxCustomCategories = 255 - static_cast<u32>(EInventorySortCategory::CustomStart);
	constexpr auto InfoKeys = std::to_array<const char*>({"name", "hint", "icon", "show_text"});

	u32 customCount = 0;
	const u32 lineCount = pSettings->line_count(List);
	for (u32 index = 0; index < lineCount; ++index)
	{
		const char* id = nullptr;
		const char* unused = nullptr;
		if (!pSettings->r_line(List, index, &id, &unused) || !id || !*id)
		{
			continue;
		}

		const bool isDuplicate = std::ranges::any_of(Categories, [id](const auto& entry)
		{
			return entry.second.IsCustom && !xr_strcmp(entry.second.Id.c_str(), id);
		});
		if (isDuplicate)
		{
			continue;
		}
		if (customCount >= MaxCustomCategories)
		{
			Msg("! CInventorySorter: custom category limit reached, skip [%s]", id);
			continue;
		}

		string256 section;
		xr_strconcat(section, List, ":", id);

		const auto category = static_cast<EInventorySortCategory>(
			static_cast<u32>(EInventorySortCategory::CustomStart) + customCount++);
		SInventorySortCategoryInfo& info = Categories[category];
		info.Id = id;
		info.Name = pSettings->r_string(section, "name");
		info.Hint = "";
		info.IsCustom = true;
		ReadInventorySortInfo(section, info);

		const u32 itemCount = pSettings->line_count(section);
		for (u32 itemIndex = 0; itemIndex < itemCount; ++itemIndex)
		{
			const char* key = nullptr;
			const char* value = nullptr;
			if (!pSettings->r_line(section, itemIndex, &key, &value) || !key || !*key)
			{
				continue;
			}

			const bool isInfoKey = std::ranges::any_of(InfoKeys, [key](const char* infoKey) { return !xr_strcmp(key, infoKey); });
			if (!isInfoKey)
			{
				info.ItemSections.insert(shared_str(pSettings->r_string(section, key)));
			}
		}
	}
}

void CInventorySorter::LoadOrderModes()
{
	static_assert(InventoryOrderModeIds.size() == OrderModeCount);

	for (size_t index = 0; index < OrderModeCount; ++index)
	{
		MakeInventorySortInfo("st_inv_sort_order_", InventoryOrderModeIds[index], OrderModes[index]);
		LoadInventorySortInfo("inventory_sort_order", OrderModes[index]);
	}
}

std::optional<EInventorySortCategory> CInventorySorter::FindCategory(const shared_str& id) const
{
	for (const auto& [category, info] : Categories | std::views::reverse)
	{
		if (info.Id == id)
		{
			return category;
		}
	}
	return std::nullopt;
}

std::optional<EInventoryOrderMode> CInventorySorter::FindOrderMode(const shared_str& id) const
{
	for (size_t index = 0; index < OrderModeCount; ++index)
	{
		if (OrderModes[index].Id == id)
		{
			return static_cast<EInventoryOrderMode>(index);
		}
	}
	return std::nullopt;
}

const SInventorySortCategoryInfo* CInventorySorter::GetCategoryInfo(EInventorySortCategory category) const
{
	const auto found = Categories.find(category);
	return found != Categories.end() ? &found->second : nullptr;
}

const SInventorySortInfo& CInventorySorter::GetOrderModeInfo(EInventoryOrderMode mode) const
{
	return OrderModes[static_cast<size_t>(mode)];
}

EInventorySortCategory CInventorySorter::GetTypeCycleCategory(u8 cycleIndex) const
{
	if (cycleIndex >= Categories.size())
	{
		return EInventorySortCategory::All;
	}
	return std::next(Categories.begin(), cycleIndex)->first;
}

bool CInventorySorter::MatchesCategory(PIItem item, EInventorySortCategory category) const
{
	switch (category)
	{
	case EInventorySortCategory::All:
		return true;
	case EInventorySortCategory::Weapons:
		return smart_cast<CWeapon*>(item) != nullptr;
	case EInventorySortCategory::Ammo:
		return smart_cast<CWeaponAmmo*>(item) != nullptr || smart_cast<CGrenade*>(item) != nullptr;
	case EInventorySortCategory::Armor:
		return smart_cast<CCustomOutfit*>(item) != nullptr || smart_cast<CHelmet*>(item) != nullptr;
	case EInventorySortCategory::Devices:
		return smart_cast<CCustomDevice*>(item) != nullptr || smart_cast<CTorch*>(item) != nullptr ||
			smart_cast<CPda*>(item) != nullptr || smart_cast<CCustomDetector*>(item) != nullptr;
	case EInventorySortCategory::Consumables:
		return smart_cast<CEatableItem*>(item) != nullptr;
	case EInventorySortCategory::Artefacts:
		return smart_cast<CArtefact*>(item) != nullptr;
	case EInventorySortCategory::Attachments:
		return smart_cast<CScope*>(item) != nullptr || smart_cast<CSilencer*>(item) != nullptr ||
			smart_cast<CGrenadeLauncher*>(item) != nullptr;
	default:
	{
		const SInventorySortCategoryInfo* info = GetCategoryInfo(category);
		return info && info->IsCustom && info->ItemSections.contains(item->object().cNameSect());
	}
	}
}

EInventorySortCategory CInventorySorter::GetItemCategory(PIItem item) const
{
	for (const EInventorySortCategory category : Categories | std::views::keys)
	{
		if (category != EInventorySortCategory::All && MatchesCategory(item, category))
		{
			return category;
		}
	}
	return EInventorySortCategory::All;
}

void CInventorySorter::FilterByCategory(TIItemContainer& items, EInventorySortCategory category) const
{
	std::erase_if(items, [this, category](PIItem item) { return !MatchesCategory(item, category); });
}

void CInventorySorter::ApplyOrder(TIItemContainer& items, EInventoryOrderMode mode, const SInventoryOrderOptions& options) const
{
	const auto sortBy = [&items](auto&& comparer)
	{
		std::stable_sort(items.begin(), items.end(), comparer);
	};

	switch (mode)
	{
	case EInventoryOrderMode::ByType:
	{
		const EInventorySortCategory pivot = GetTypeCycleCategory(options.TypeCycle);
		const auto makeKey = [this, pivot](PIItem item)
		{
			const EInventorySortCategory category = GetItemCategory(item);
			const u8 priority = category == EInventorySortCategory::All ? InventoryUnknownPriority : static_cast<u8>(category);
			return std::tuple(!MatchesCategory(item, pivot), priority);
		};
		sortBy([&makeKey](PIItem left, PIItem right)
		{
			const auto leftKey = makeKey(left);
			const auto rightKey = makeKey(right);
			return leftKey != rightKey ? leftKey < rightKey : InventoryUtilities::GreaterRoomInRuck(left, right);
		});
		break;
	}
	case EInventoryOrderMode::ByWeight:
		sortBy([&options](PIItem left, PIItem right) { return OrderInventoryByWeight(left, right, options.WeightDescending); });
		break;
	case EInventoryOrderMode::ByCondition:
		sortBy([&options](PIItem left, PIItem right) { return OrderInventoryByCondition(left, right, options.ConditionDescending); });
		break;
	case EInventoryOrderMode::ByCost:
		sortBy([&options](PIItem left, PIItem right) { return OrderInventoryByCost(left, right, options.CostDescending); });
		break;
	case EInventoryOrderMode::ByImportance:
		sortBy(OrderInventoryByImportance);
		break;
	case EInventoryOrderMode::ByNovelty:
		sortBy([&options](PIItem left, PIItem right) { return OrderInventoryByNovelty(left, right, options.NoveltyDescending); });
		break;
	default:
		sortBy(InventoryUtilities::GreaterRoomInRuck);
		break;
	}
}
